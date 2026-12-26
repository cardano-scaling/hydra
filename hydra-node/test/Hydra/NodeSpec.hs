{-# LANGUAGE DuplicateRecordFields #-}

module Hydra.NodeSpec where

import Data.Secret (Secret, withSecret)
import Hydra.Prelude hiding (label)
import Test.Hydra.Prelude

import Conduit (MonadUnliftIO, yieldMany)
import Control.Concurrent.Class.MonadSTM (check, modifyTVar, newEmptyTMVarIO, newTVarIO, putTMVar, readTMVar, readTVarIO, writeTVar)
import Control.Concurrent.PersistentQueue (newPersistentQueue, writePersistentQueue)
import Control.Exception (IOException)
import Control.Tracer.JSON (Tracer, nullTracer, showLogsOnFailure, traceInTVar)
import Control.Tracer.JSON qualified as Logging
import Data.EventSource (EventSink (..), EventSource (..), getEventId, mkEventSink)
import Data.EventSource.Rotation (EventStore (..), LogId)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Hydra.API.ClientInput (ClientInput (..))
import Hydra.API.Server (Server (..), mkTimedServerOutputFromStateEvent, updateSeenSnapshot)
import Hydra.API.ServerOutput (ClientMessage (..), ServerOutput (..), TimedServerOutput (..))
import Hydra.API.ServerOutput qualified as ServerOutput
import Hydra.Cardano.Api (SigningKey)
import Hydra.Cardano.Api qualified as Api
import Hydra.Chain (Chain (..), ChainEvent (..), OnChainTx (..), PostChainTx (..), PostTxError (..))
import Hydra.Chain.ChainState (ChainSlot (..), IsChainState (..))
import Hydra.HeadLogic (Effect (..), Input (..), StateChanged (..), TTL)
import Hydra.HeadLogic qualified as Head
import Hydra.HeadLogic.Outcome (RetryPolicy (..))
import Hydra.HeadLogic.StateEvent (StateEvent (..), mkCheckpoint)
import Hydra.HeadLogicSpec (inFanoutProgressDistributed, inOpenState, receiveMessage, receiveMessageFrom, testSnapshot)
import Hydra.Ledger.Simple (SimpleChainState (..), SimpleTx (..), simpleLedger)
import Hydra.Network (Network (..), StallReason (..))
import Hydra.Network qualified as Network
import Hydra.Network.Message (Message (..), NetworkEvent (..))
import Hydra.Node (
  DraftHydraNode,
  HydraNode (..),
  HydraNodeLog (..),
  NodeStateHandler (..),
  broadcastStallBounds,
  checkHeadState,
  connect,
  hydrate,
  initEnvironment,
  monitorBroadcast,
  processEffects,
  runHydraNode,
  stepHydraNode,
  withNetworkOutbox,
 )
import Hydra.Node.Environment as Environment
import Hydra.Node.InputQueue (InputQueue (..), Queued (queuedItem))
import Hydra.Node.Outbox (Outbox (..), StallBounds (..), newOutbox)
import Hydra.Node.ParameterMismatch (ParameterMismatch (..))
import Hydra.Node.RunConfig (parseRunConfig)
import Hydra.Node.State (ChainPointTime (..), Deposit (..), DepositStatus (..), NodeState (..), consumeDeposit, depositRetentionHorizon, initNodeState, initialChainTime, pendingDeposits, recordDeposit, rollbackDeposits)
import Hydra.Node.Stats qualified as Stats
import Hydra.Node.UnsyncedPeriod (defaultUnsyncedPeriodFor)
import Hydra.Options (CardanoChainConfig (..), ChainConfig (..), RunOptions (..), defaultCardanoChainConfig, defaultContestationPeriod, defaultDepositActivation, defaultDepositPeriod, defaultRunOptions, defaultUnsyncedPeriod)
import Hydra.Tx.ContestationPeriod (ContestationPeriod (..))
import Hydra.Tx.Crypto (HydraKey, getVerificationKey, sign)
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.Party (Party, deriveParty)
import Hydra.Tx.Snapshot qualified as Snapshot
import System.FilePath ((</>))
import Test.Hydra.HeadLogic.Outcome (genStateChanged)
import Test.Hydra.HeadLogic.StateEvent (genStateEvent)
import Test.Hydra.Ledger.Simple (aValidTx, utxoRefs)
import Test.Hydra.Node.Fixture (testEnvironment)
import Test.Hydra.Node.State ()
import Test.Hydra.Tx.Fixture (
  alice,
  aliceSk,
  bob,
  bobSk,
  carol,
  carolSk,
  cperiod,
  deriveOnChainId,
  testHeadId,
  testHeadSeed,
 )
import Test.Hydra.Tx.Gen (genKeyPair)
import Test.QuickCheck (classify, counterexample, elements, forAllBlind, forAllShrink, forAllShrinkBlind, generate, idempotentIOProperty, listOf, listOf1, resize, (==>))
import Test.Util (isStrictlyMonotonic)

spec :: Spec
spec = parallel $ do
  describe "loaded signing roster" $
    forM_ [True, False] $ \duplicateHydra ->
      it (if duplicateHydra then "rejects duplicate Hydra identities in different files" else "rejects duplicate Cardano identities in different files") $
        withTempDir "signing-roster" $ \dir -> do
          (_, ownCardano) <- generate genKeyPair
          (firstCardano, _) <- generate genKeyPair
          (secondCardano, _) <- generate genKeyPair
          withSecret aliceSk $ writeRosterKey (dir </> "own.hydra")
          writeRosterKey (dir </> "own.cardano") ownCardano
          writeRosterKey (dir </> "one.hydra") (getVerificationKey bobSk)
          writeRosterKey (dir </> "two.hydra") (getVerificationKey $ if duplicateHydra then bobSk else carolSk)
          writeRosterKey (dir </> "one.cardano") firstCardano
          writeRosterKey (dir </> "two.cardano") (if duplicateHydra then secondCardano else firstCardano)
          let options =
                defaultRunOptions
                  { hydraSigningKey = dir </> "own.hydra"
                  , hydraVerificationKeys = [dir </> "one.hydra", dir </> "two.hydra"]
                  , chainConfig =
                      Cardano
                        defaultCardanoChainConfig
                          { hydraScriptsTxId = [fromString (replicate 64 '0')]
                          , cardanoSigningKey = dir </> "own.cardano"
                          , cardanoVerificationKeys = [dir </> "one.cardano", dir </> "two.cardano"]
                          }
                  }
          config <- either (fail . show) pure $ parseRunConfig options
          initEnvironment config `shouldThrow` \(err :: IOException) -> "distinct Hydra and Cardano" `Text.isInfixOf` toText (displayException err)

  describe "live broadcast monitoring" $ do
    it "reports a change of stall cause even while continuously stalled" $ failAfter 8 $ do
      cause <- newTVarIO NoProgress
      node <- hydrate nullTracer testEnvironment simpleLedger 0 (mockEventStore []) [] >>= notConnect
      let outbox =
            (networkOutbox node)
              { outboxStalled = Just . (,7) <$> readTVarIO cause
              , stallBounds = StallBounds 1 100
              }
          readReport = queuedItem <$> dequeue (inputQueue node)
      withAsyncLabelled ("test-monitor", monitorBroadcast node{networkOutbox = outbox}) $ \_ -> do
        readReport `shouldReturn` NetworkInput 1 (ConnectivityEvent $ Network.BroadcastStalled 7 NoProgress)
        atomically $ writeTVar cause BacklogFull
        readReport `shouldReturn` NetworkInput 1 (ConnectivityEvent $ Network.BroadcastStalled 7 BacklogFull)

    it "keeps sampling live health when the advisory input queue is full" $ failAfter 8 $ do
      logs <- newTVarIO []
      let tracer :: Tracer IO (HydraNodeLog SimpleTx)
          tracer = traceInTVar logs "broadcast-health"
      node <- hydrate tracer testEnvironment simpleLedger 0 (mockEventStore []) [] >>= notConnect
      forM_ [1 .. 100 :: Int] $ \_ -> enqueue (inputQueue node) (ClientInput Init)
      let outbox =
            (networkOutbox node)
              { outboxStalled = pure $ Just (NoProgress, 7)
              , stallBounds = StallBounds 1 100
              }
      withAsyncLabelled ("test-monitor-full", monitorBroadcast node{networkOutbox = outbox}) $ \_ ->
        atomically $ do
          entries <- readTVar logs
          -- The third poll must still run after the second poll attempted
          -- to notify a full queue. A blocking enqueue cannot reach it.
          check $ length [() | Logging.Envelope{message = BroadcastHealth{}} <- entries] >= 3

  describe "decommit lifecycle gauges" $ do
    let initial = inOpenState [alice]
        decommit = SimpleTx 42 mempty (utxoRefs [42])
        request ns = Head.aggregateNodeState ns (Head.DecommitRecorded testHeadId decommit)
        approve number version ns =
          let snapshot :: Snapshot.Snapshot SimpleTx
              snapshot = (testSnapshot number version [] mempty){Snapshot.utxoToDecommit = Just (utxoRefs [42])}
           in Head.aggregateNodeState ns (Head.SnapshotConfirmed testHeadId (Just snapshot) mempty)
        settle version ns = Head.aggregateNodeState ns (Head.DecommitFinalized (SimpleChainState 2) testHeadId (utxoRefs [42]) version)
        requested = request initial
        approved = approve 1 0 requested
        settled = settle 1 approved
        stateOf = Stats.decommitState . Stats.nodeStats 0 0

    it "clears approval on settlement and reports a subsequent decommit" $ do
      let requestedAgain = request settled
          approvedAgain = approve 2 1 requestedAgain
      map stateOf [initial, requested, approved, settled, requestedAgain, approvedAgain, settle 2 approvedAgain]
        `shouldBe` ["none", "requested", "approved", "none", "requested", "approved", "none"]

    it "preserves logical decommit state across rollback and settlement replay" $ do
      let rollback ns = Head.aggregateNodeState ns (Head.ChainRolledBack $ SimpleChainState 0)
      stateOf (rollback approved) `shouldBe` "approved"
      -- Rollback retains the coordinated version and the settled snapshot as
      -- recovery evidence; it must not turn that snapshot into a new approval.
      stateOf (rollback settled) `shouldBe` "none"
      stateOf (settle 1 $ rollback settled) `shouldBe` "none"

  describe "deposit lifecycle tracking" $ do
    let s0 = initNodeState 0 :: NodeState SimpleTx
        record slot i = recordDeposit (ChainSlot slot) i (testDeposit i)

    it "derives pending deposit gauges from rollback-corrected state" $ do
      let observed = record 1 1 s0
          consumed = consumeDeposit (ChainSlot 2) 1 observed
          restored = rollbackDeposits (ChainSlot 1) consumed
          count :: NodeState SimpleTx -> Int
          count ns =
            let gauges = Stats.nodeStats 0 0 ns
             in Stats.inactiveDeposits gauges + Stats.activeDeposits gauges + Stats.expiredDeposits gauges
      map count [observed, consumed, restored] `shouldBe` [1, 0, 1]

    it "a consumed deposit is no longer pending" $ do
      let s1 = record 1 1 s0
      pendingDeposits s1 `shouldBe` Map.singleton 1 (testDeposit 1)
      pendingDeposits (consumeDeposit (ChainSlot 2) 1 s1) `shouldBe` mempty

    it "rollbackDeposits drops deposits recorded after the rolled back slot" $ do
      let s1 = record 5 1 s0
      pendingDeposits (rollbackDeposits (ChainSlot 4) s1) `shouldBe` mempty
      -- The rollback point is the last common block: a deposit recorded AT the
      -- rolled back slot is still on chain.
      pendingDeposits (rollbackDeposits (ChainSlot 5) s1) `shouldBe` Map.singleton 1 (testDeposit 1)

    it "rollbackDeposits resurfaces deposits consumed after the rolled back slot" $ do
      let s1 = consumeDeposit (ChainSlot 10) 1 (record 1 1 s0)
      pendingDeposits (rollbackDeposits (ChainSlot 9) s1) `shouldBe` Map.singleton 1 (testDeposit 1)
      -- A consumption AT the rolled back slot is still on chain.
      pendingDeposits (rollbackDeposits (ChainSlot 10) s1) `shouldBe` mempty

    -- Consumed deposits beyond 'depositRetentionHorizon' can never be
    -- resurfaced by a rollback (no real chain rolls back that deep), so they
    -- are pruned to bound the persisted state; unconsumed deposits stay
    -- recoverable indefinitely.
    it "prunes consumed deposits beyond the retention horizon, keeping unconsumed ones" $ do
      let ChainSlot horizon = depositRetentionHorizon
          s1 =
            record (horizon + 100) 3
              . consumeDeposit (ChainSlot 2) 1
              . record 1 2
              . record 1 1
              $ s0
      Map.keys (deposits s1) `shouldBe` [2, 3]

    it "a rollback deeper than the horizon cannot resurface a pruned deposit" $ do
      let ChainSlot horizon = depositRetentionHorizon
          s1 =
            record (horizon + 100) 2
              . consumeDeposit (ChainSlot 3) 1
              . record 1 1
              $ s0
      -- Deposit 1's consumption is beyond the horizon by the time deposit 2 is
      -- recorded, so it was pruned: a rollback reaching before its consumption
      -- slot yields a missing deposit (which converges by re-observing its
      -- deposit transaction), never a stale one.
      pendingDeposits (rollbackDeposits (ChainSlot 2) s1) `shouldBe` mempty
  -- Set up a hydrate function with fixtures curried
  let setupHydrate ::
        ( ( EventStore (StateEvent SimpleTx) IO ->
            [EventSink (StateEvent SimpleTx) IO] ->
            IO (DraftHydraNode SimpleTx IO)
          ) ->
          IO ()
        ) ->
        IO ()
      setupHydrate action =
        showLogsOnFailure "NodeSpec" $ \tracer -> do
          let testHydrate = hydrate tracer testEnvironment simpleLedger 0
          action testHydrate

  describe "hydrate" $ do
    around setupHydrate $ do
      it "reads the event source only once when there are no replay sinks" $ \testHydrate -> do
        sourceReads <- newIORef (0 :: Int)
        let store =
              EventStore
                { eventSource = EventSource $ liftIO $ modifyIORef' sourceReads (+ 1)
                , eventSink = mockSink
                , rotate = \_ _ -> pure ()
                }
        void $ testHydrate store []
        readIORef sourceReads `shouldReturn` 1

      it "replays a large log in bounded batches to every sink" $ \testHydrate -> do
        now <- getCurrentTime
        batches <- newIORef []
        let events = [StateEvent i Head.NetworkConnected now | i <- [0 .. 2500]]
            sink = EventSink{putEvent = \_ -> failure "Expected batched replay", putEvents = \batch -> modifyIORef' batches (<> [batch])}
        (otherSink, readOtherSink) <- createRecordingSink
        void $ testHydrate (mockEventStore events) [sink, otherSink]
        received <- readIORef batches
        map length received `shouldBe` [1000, 1000, 501]
        concat received `shouldBe` events
        readOtherSink `shouldReturn` events

      it "loads events from source into all sinks" $ \testHydrate ->
        forAllShrink (listOf $ genStateChanged testEnvironment >>= genStateEvent) shrink $
          \someEvents -> do
            (mockSink1, getMockSinkEvents1) <- createRecordingSink
            (mockSink2, getMockSinkEvents2) <- createRecordingSink
            void $ testHydrate (mockEventStore someEvents) [mockSink1, mockSink2]

            getMockSinkEvents1 `shouldReturn` someEvents
            getMockSinkEvents2 `shouldReturn` someEvents

      it "event ids are consistent" $ \testHydrate ->
        forAllShrink (listOf $ genStateChanged testEnvironment >>= genStateEvent) shrink $
          \someEvents -> do
            (sink, getSinkEvents) <- createRecordingSink

            void $ testHydrate (mockEventStore someEvents) [sink]

            seenEvents <- getSinkEvents
            getEventId <$> seenEvents `shouldBe` getEventId <$> someEvents

      it "fails if one sink fails" $ \testHydrate ->
        forAllShrink (listOf1 $ genStateChanged testEnvironment >>= genStateEvent) shrink $
          \someEvents -> do
            let genSinks :: Gen (EventSink (StateEvent SimpleTx) IO)
                genSinks = elements [mockSink, failingSink]
                failingSink :: EventSink (StateEvent SimpleTx) IO
                failingSink =
                  mkEventSink (\_ -> failure "failing putEvent sink called")
            forAllBlind (listOf genSinks) $ \sinks ->
              testHydrate (mockEventStore someEvents) (sinks <> [failingSink])
                `shouldThrow` \(_ :: HUnitFailure) -> True

      it "checks head state" $ \testHydrate ->
        forAllShrink arbitrary shrink $ \env ->
          forAllShrink arbitrary shrink $ \now ->
            env
              /= testEnvironment
              ==> do
                -- XXX: This is very tied to the fact that 'HeadOpened' results in
                -- a head state that gets checked by 'checkHeadState'
                let genEvent = do
                      StateEvent
                        <$> arbitrary
                        <*> (HeadOpened (mkHeadParameters env) <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary)
                        <*> pure now
                forAllShrink genEvent shrink $ \incompatibleEvent ->
                  testHydrate (mockEventStore [incompatibleEvent]) []
                    `shouldThrow` \(_ :: ParameterMismatch) -> True

  describe "runHydraNode" $ do
    it "finalizes after a failed fanout repost on restart with a full input queue" $
      failAfter 60 $
        showLogsOnFailure "NodeSpec" $ \tracer -> do
          let outputs = utxoRefs [1]
              pendingFanout = inFanoutProgressDistributed [alice, bob, carol] outputs mempty Head.AutoDrain
              store = mockEventStore [mkCheckpoint pendingFanout 0 initialChainTime]
              env = testEnvironment{Environment.contestationPeriod = defaultContestationPeriod}
              expectedError = FailedToPostTx{failureReason = "already spent", failingTx = aValidTx 1}
          (node, getServerOutputs) <-
            hydrate tracer env simpleLedger 0 store []
              >>= notConnect
              >>= throwExceptionOnPostTx expectedError
              >>= recordServerOutputs

          -- The fanout landed while the node was down. Chain sync fills the queue
          -- before startup tries to post the same step again.
          let InputQueue{enqueue, tryEnqueue} = inputQueue node
              fillQueue slot = do
                let tick = Tick (addUTCTime (fromIntegral slot) initialChainTime) (ChainSlot slot)
                whenM (tryEnqueue $ ChainInput tick) $ fillQueue (slot + 1)
          enqueue $ observationInput OnFanoutTx{headId = testHeadId, fanoutUTxO = outputs}
          fillQueue 1

          let awaitFailure = void . awaitRecorded getServerOutputs $ \case
                Right PostTxOnChainFailed{postChainTx = FanoutTx{}, postTxError} -> postTxError == expectedError
                _ -> False
          raceLabelled ("run-hydra-node", runHydraNode node) ("await-fanout-failure", awaitFailure)
            `shouldReturn` Right ()

          recorded <- getServerOutputs
          [event | Left event@HeadIsFinalized{} <- recorded] `shouldBe` [HeadIsFinalized testHeadId outputs]
          let NodeStateHandler{queryNodeState} = nodeStateHandler node
          headState <$> atomically queryNodeState `shouldReturn` Head.Finalized (Head.FinalizedState testHeadId 0)

  describe "stepHydraNode" $ do
    around setupHydrate $ do
      it "events are sent to all sinks" $ \testHydrate -> do
        (mockSink1, getMockSinkEvents1) <- createRecordingSink
        (mockSink2, getMockSinkEvents2) <- createRecordingSink

        testHydrate (mockEventStore []) [mockSink1, mockSink2]
          >>= notConnect
          >>= primeWith inputsToOpenHead
          >>= runToCompletion

        events <- getMockSinkEvents1
        events `shouldNotBe` []
        getMockSinkEvents2 `shouldReturn` events

      it "event ids are strictly monotonic" $ \testHydrate -> do
        -- NOTE: Arbitrary inputs in open head state results more likely in
        -- multiple state change events per input (during tx processing).
        let genInputs = do
              -- Resize to reducing complexity of additional input contents
              someInput <- resize 1 arbitrary
              pure $ inputsToOpenHead <> [someInput]

        forAllShrinkBlind genInputs shrink $ \someInputs ->
          idempotentIOProperty $ do
            (sink, getSinkEvents) <- createRecordingSink
            testHydrate (mockEventStore []) [sink]
              >>= notConnect
              >>= primeWith someInputs
              >>= runToCompletion

            events <- getSinkEvents
            let eventIds = getEventId <$> events
            pure $
              isStrictlyMonotonic eventIds
                & counterexample "Not strictly monotonic"
                & counterexample ("Event ids: " <> show eventIds)
                & counterexample ("Events: " <> show events)
                & counterexample ("Inputs: " <> show someInputs)
                & classify (null eventIds) "empty list of events"

      it "can continue after re-hydration" $ \testHydrate ->
        failAfter 10 $ do
          eventStore <- createMockEventStore

          testHydrate eventStore []
            >>= notConnect
            >>= primeWithTime
            >>= primeWith inputsToOpenHead
            >>= runToCompletion

          (recordingSink, getRecordedEvents) <- createRecordingSink

          (node, getServerOutputs) <-
            testHydrate eventStore [recordingSink]
              >>= notConnect
              >>= primeWith [receiveMessage ReqTx{transaction = aValidTx 1}]
              >>= recordServerOutputs
          runToCompletion node

          getServerOutputs >>= (`shouldContain` [Left TxValid{headId = testHeadId, transactionId = 1}])

          -- Ensures that event ids are correctly loaded in hydrate
          events <- getRecordedEvents
          getEventId <$> events `shouldSatisfy` isStrictlyMonotonic

    it "emits a single ReqSn as leader, even after multiple ReqTxs" $
      showLogsOnFailure "NodeSpec" $ \tracer -> do
        -- NOTE(SN): Sequence of parties in OnInitTx of 'inputsToOpenHead' is
        -- relevant, so alice is the (initial) snapshot leader
        let inputs =
              inputsToOpenHead
                <> [ receiveMessage ReqTx{transaction = aValidTx 1}
                   , receiveMessage ReqTx{transaction = aValidTx 2}
                   , receiveMessage ReqTx{transaction = aValidTx 3}
                   ]
        (node, getNetworkEvents) <-
          testHydraNode tracer aliceSk [bob, carol] cperiod inputs
            >>= recordNetwork
        runToCompletion node
        getNetworkEvents `shouldReturn` [ReqSn 0 1 [1] Nothing Nothing]

    it "parks network inputs received while catching up instead of looping forever" $
      -- Regression test: while a node is still catching up, network inputs are
      -- rejected with 'WaitOnNodeInSync'. They must be held until the node is
      -- in sync rather than re-enqueued in a tight loop forever (which hung the
      -- node, and timed out CI after 6h). We deliberately omit 'primeWithTime'
      -- so the node stays in 'NodeCatchingUp'.
      failAfter 10 $
        showLogsOnFailure "NodeSpec" $ \tracer -> do
          node <-
            hydrate tracer testEnvironment simpleLedger 0 (mockEventStore []) []
              >>= notConnect
              >>= primeWith [receiveMessage ReqTx{transaction = aValidTx 1}]
          runToCompletion node

    it "rejects client inputs received while catching up" $
      -- Omitting 'primeWithTime' leaves the node in 'NodeCatchingUp'.
      failAfter 5 $
        showLogsOnFailure "NodeSpec" $ \tracer -> do
          (node, getServerOutputs) <-
            hydrate tracer testEnvironment simpleLedger 0 (mockEventStore []) []
              >>= notConnect
              >>= primeWith [ClientInput Init]
              >>= recordServerOutputs
          runToCompletion node
          outputs <- getServerOutputs
          outputs
            `shouldSatisfy` any
              ( \case
                  Right RejectedInputBecauseUnsynced{} -> True
                  _ -> False
              )

    it "rotates snapshot leaders" $ failAfter 5 $ do
      showLogsOnFailure "NodeSpec" $ \tracer -> do
        let tx1 = SimpleTx{txSimpleId = 1, txInputs = mempty, txOutputs = utxoRefs [4]}
            sn1 = testSnapshot 1 0 [] (utxoRefs [])
            inputs =
              inputsToOpenHead
                <> [ receiveMessage ReqSn{snapshotVersion = 0, snapshotNumber = 1, transactionIds = mempty, depositTxId = Nothing, decommitTx = Nothing}
                   , receiveMessageFrom alice $ AckSn (sign aliceSk sn1) 1
                   , receiveMessageFrom bob $ AckSn (sign bobSk sn1) 1
                   , receiveMessageFrom carol $ AckSn (sign carolSk sn1) 1
                   , receiveMessage ReqTx{transaction = tx1}
                   ]

        (node, getNetworkEvents) <-
          testHydraNode tracer bobSk [alice, carol] cperiod inputs
            >>= recordNetwork
        runToCompletion node

        getNetworkEvents `shouldReturn` [AckSn (sign bobSk sn1) 1, ReqSn 0 2 [1] Nothing Nothing]

    it "processes out-of-order AckSn" $ failAfter 5 $ do
      showLogsOnFailure "NodeSpec" $ \tracer -> do
        let snapshot = testSnapshot 1 0 [] mempty
            sigBob = sign bobSk snapshot
            sigAlice = sign aliceSk snapshot
            inputs =
              inputsToOpenHead
                <> [ receiveMessageFrom bob AckSn{signed = sigBob, snapshotNumber = 1}
                   , receiveMessage ReqSn{snapshotVersion = 0, snapshotNumber = 1, transactionIds = [], decommitTx = Nothing, depositTxId = Nothing}
                   ]
        (node, getNetworkEvents) <-
          testHydraNode tracer aliceSk [bob, carol] cperiod inputs
            >>= recordNetwork
        runToCompletion node
        getNetworkEvents `shouldReturn` [AckSn{signed = sigAlice, snapshotNumber = 1}]

    it "notifies client when postTx throws PostTxError" $
      showLogsOnFailure "NodeSpec" $ \tracer -> do
        let inputs :: [Input SimpleTx] = [ClientInput Init]
        let tx = aValidTx 1
        let expectedError = FailedToPostTx{failureReason = "unknown failure", failingTx = tx}
        (node, getServerOutputs) <-
          testHydraNode tracer aliceSk [bob, carol] cperiod inputs
            >>= throwExceptionOnPostTx expectedError
            >>= recordServerOutputs

        runToCompletion node

        outputs <- getServerOutputs
        let isPostTxOnChainFailed :: Either (ServerOutput SimpleTx) (ClientMessage SimpleTx) -> Bool
            isPostTxOnChainFailed = \case
              Right PostTxOnChainFailed{postTxError} -> postTxError == expectedError
              _ -> False

        any isPostTxOnChainFailed outputs `shouldBe` True

    it "reports a failed postTx while the input queue is full" $
      failAfter 60 $
        showLogsOnFailure "NodeSpec" $ \tracer -> do
          let expectedError = FailedToPostTx{failureReason = "unknown failure", failingTx = aValidTx 1}
          (node, getServerOutputs) <-
            testHydraNode tracer aliceSk [bob, carol] cperiod [ClientInput Init]
              >>= recordServerOutputs
          let InputQueue{tryEnqueue} = inputQueue node
              fillQueue = whenM (tryEnqueue $ ClientInput Close) fillQueue
              failingNode = node{oc = mockChain{postTx = \_ -> fillQueue >> throwIO expectedError}}
          void . withRunningHydraNode failingNode $
            awaitRecorded getServerOutputs $ \case
              Right PostTxOnChainFailed{postTxError} -> postTxError == expectedError
              _ -> False

    it "signs snapshot even if it has seen conflicting transactions" $
      failAfter 10 $
        showLogsOnFailure "NodeSpec" $ \tracer -> do
          let tx1 = aValidTx 1
              tx2 = SimpleTx{txSimpleId = 2, txInputs = utxoRefs [1], txOutputs = utxoRefs [4]}
              tx3 = SimpleTx{txSimpleId = 3, txInputs = utxoRefs [1], txOutputs = utxoRefs [5]}
              inputs =
                inputsToOpenHead
                  <> [ NetworkInput testTTL $ ReceivedMessage{sender = alice, msg = ReqTx{transaction = tx1}}
                     , NetworkInput testTTL $ ReceivedMessage{sender = alice, msg = ReqTx{transaction = tx2}}
                     , NetworkInput testTTL $ ReceivedMessage{sender = carol, msg = ReqTx{transaction = tx3}}
                     , -- Alice's ledger decides whether tx2 or tx3 wins
                       NetworkInput testTTL $
                        ReceivedMessage
                          { sender = alice
                          , msg =
                              ReqSn
                                { snapshotVersion = 0
                                , snapshotNumber = 1
                                , transactionIds = [1, 2]
                                , decommitTx = Nothing
                                , depositTxId = Nothing
                                }
                          }
                     ]
          (node, getNetworkEvents) <-
            testHydraNode tracer bobSk [alice, carol] cperiod inputs
              >>= recordNetwork
          runToCompletion node
          getNetworkEvents
            `shouldReturn` [ AckSn
                              { signed = sign bobSk $ testSnapshot 1 0 [tx2] (utxoRefs [4])
                              , snapshotNumber = 1
                              }
                           ]

    it "keeps processing chain and client inputs while broadcast blocks" $
      -- Regression test for GHSA-3mmr-q43p-g6p2. 'processEffects' calls
      -- 'broadcast' inline on the single input-processing thread, and the
      -- shipped 'broadcast' is 'writePersistentQueue' over the 100-slot
      -- 'pending-broadcast' queue, which blocks once full. That queue is only
      -- drained by 'broadcastMessages', which retries forever while our etcd
      -- member has no quorum. So the 101st outbound message wedged the whole
      -- node: no chain observation, no client Close, no contest.
      failAfter 60 $
        showLogsOnFailure "NodeSpec" $ \tracer ->
          withTempDir "hydra-node-pending-broadcast" $ \tmp -> do
            -- Confirm snapshot 1 first: 'onOpenChainCloseTx' only contests a
            -- close whose snapshot number is below our confirmed one.
            let sn1 = testSnapshot 1 0 [] (utxoRefs [])
                setupInputs =
                  inputsToOpenHead
                    <> [ receiveMessage ReqSn{snapshotVersion = 0, snapshotNumber = 1, transactionIds = mempty, decommitTx = Nothing, depositTxId = Nothing}
                       , receiveMessageFrom alice $ AckSn (sign aliceSk sn1) 1
                       , receiveMessageFrom bob $ AckSn (sign bobSk sn1) 1
                       , receiveMessageFrom carol $ AckSn (sign carolSk sn1) 1
                       ]
            (setupNode, getPostedTxs) <-
              testHydraNode tracer bobSk [alice, carol] cperiod setupInputs
                >>= recordChain
            runToCompletion setupNode

            -- From here 'broadcast' is the shipped one, over a queue nobody
            -- drains: a node whose etcd member has lost quorum.
            queue <- newPersistentQueue nullTracer (tmp </> "pending-broadcast") 100
            let node = setupNode{hn = Network{broadcast = writePersistentQueue nullTracer queue}}
                InputQueue{enqueue} = inputQueue node
                feed = do
                  -- One 'ReqTx' broadcast per 'NewTx', so this overruns the
                  -- 100 slots.
                  forM_ [1 .. 150] $ \i -> enqueue $ ClientInput NewTx{transaction = aValidTx i}
                  -- NOTE: 'Close' is only handled in an open head while the
                  -- observation moves us to closed, so it has to go first.
                  enqueue $ ClientInput Close
                  enqueue . observationInput $
                    OnCloseTx
                      { headId = testHeadId
                      , snapshotNumber = 0
                      , contestationDeadline = addUTCTime 3600 initialChainTime
                      , signatures = mempty
                      }

            -- NOTE: the input queue is bounded at 100 and 'enqueue' blocks
            -- when full, so the test thread must not feed the inputs itself.
            withRunningHydraNode node $
              withAsyncLabelled ("feed-inputs", feed) $ \_ -> do
                void . awaitRecorded getPostedTxs $ \case
                  CloseTx{} -> True
                  _ -> False
                void . awaitRecorded getPostedTxs $ \case
                  ContestTx{} -> True
                  _ -> False

    it "processes client inputs after a restart with a full pending-broadcast queue" $
      -- Second half of GHSA-3mmr-q43p-g6p2: 'newPersistentQueue' sizes the
      -- queue 'max (length paths) capacity' and reloads every persisted item,
      -- so a node that wedged with a full 'pending-broadcast' directory comes
      -- back with no free slot at all. It then takes a single outbound
      -- message, not 101, to wedge it again.
      failAfter 60 $
        showLogsOnFailure "NodeSpec" $ \tracer ->
          withTempDir "hydra-node-pending-broadcast" $ \tmp -> do
            let dir = tmp </> "pending-broadcast"
            seed <- newPersistentQueue nullTracer dir 100
            forM_ [1 .. 100] $ \i ->
              writePersistentQueue nullTracer seed (ReqTx{transaction = aValidTx i} :: Message SimpleTx)
            queue <- newPersistentQueue nullTracer dir 100

            (setupNode, getPostedTxs) <-
              testHydraNode tracer aliceSk [bob, carol] cperiod inputsToOpenHead
                >>= recordChain
            runToCompletion setupNode

            let node = setupNode{hn = Network{broadcast = writePersistentQueue nullTracer queue}}
            -- The 'NewTx' is load-bearing: 'Close' emits no 'NetworkEffect'
            -- of its own, so without it the node never touches the queue.
            void $
              primeWith
                [ ClientInput NewTx{transaction = aValidTx 1}
                , ClientInput Close
                ]
                node
            withRunningHydraNode node $
              void . awaitRecorded getPostedTxs $ \case
                CloseTx{} -> True
                _ -> False

    it "sends a fresh snapshot acknowledgement before queued payments and keeps retries in order" $ do
      (node, getNetworkEvents) <- testHydraNode nullTracer aliceSk [bob, carol] cperiod [] >>= recordNetwork
      let ack n = AckSn (sign aliceSk $ testSnapshot n 0 [] (utxoRefs [])) n
          payments = ReqTx . aValidTx <$> [1, 2]
          batch = [ReqSn 0 1 [] Nothing Nothing, ack 1]
      processEffects node nullTracer 0 (NetworkEffect <$> payments)
      processEffects node nullTracer 0 [NetworkRetransmission RetryNow batch, NetworkEffect (ack 2)]
      drainOutbox (networkOutbox node)
      getNetworkEvents `shouldReturn` [ack 2] <> payments <> batch

    it "requests a snapshot of a broadcast payment before sending later payments" $ do
      let submitPayment = ClientInput . NewTx . aValidTx
          payment = ReqTx . aValidTx
      (node, getNetworkEvents) <-
        testHydraNode nullTracer aliceSk [bob, carol] cperiod (inputsToOpenHead <> [submitPayment 1])
          >>= recordNetwork
      runToCompletion node

      -- The first payment comes back while the next two are still queued.
      let HydraNode{nodeStateHandler = NodeStateHandler{queryNodeState}} = node
      now <- currentChainTime . chainPointTime <$> atomically queryNodeState
      forM_ [submitPayment 2, submitPayment 3, receiveMessage (payment 1)] $ \input -> do
        enqueue (inputQueue node) input
        stepHydraNode now node
      drainOutbox (networkOutbox node)
      getNetworkEvents `shouldReturn` [payment 1, ReqSn 0 1 [1] Nothing Nothing, payment 2, payment 3]

    it "keeps at most one snapshot retransmission batch in the outbox" $ do
      (node, getNetworkEvents) <- testHydraNode nullTracer aliceSk [bob, carol] cperiod [] >>= recordNetwork
      let messages = [ReqSn 0 1 [1] Nothing Nothing, ReqTx (aValidTx 1)]
      processEffects node nullTracer 0 [NetworkEffect $ ReqTx (aValidTx 2)]
      replicateM_ 10 $ processEffects node nullTracer 0 [NetworkRetransmission RetryNow messages]
      atomically (pendingActions $ networkOutbox node) `shouldReturn` 3
      processEffects node nullTracer 0 [NetworkEffect $ ReqTx (aValidTx 3)]
      atomically (pendingActions $ networkOutbox node) `shouldReturn` 4
      drainOutbox (networkOutbox node)
      getNetworkEvents `shouldReturn` [ReqTx (aValidTx 2)] <> messages <> [ReqTx (aValidTx 3)]
      processEffects node nullTracer 0 [NetworkRetransmission RetryNow messages]
      atomically (pendingActions $ networkOutbox node) `shouldReturn` 2
      drainOutbox (networkOutbox node)
      getNetworkEvents `shouldReturn` [ReqTx (aValidTx 2)] <> messages <> [ReqTx (aValidTx 3)] <> messages

    it "refuses NewTx but still closes while the broadcast is stalled" $
      -- The bound on the fix above: with 'broadcast' unable to complete, the
      -- hand-off would otherwise grow for as long as clients keep submitting.
      -- Only 'NewTx' and 'Decommit' are refused; 'Close' must still work.
      failAfter 60 $
        showLogsOnFailure "NodeSpec" $ \tracer -> do
          (setupNode, getPostedTxs) <-
            testHydraNode tracer aliceSk [bob, carol] cperiod inputsToOpenHead
              >>= recordChain
          runToCompletion setupNode

          blocked <- newEmptyTMVarIO
          -- Trip the gate on the queued count rather than on elapsed time, so
          -- the test does not hinge on how long two clock reads are apart.
          stalling <- newOutbox broadcastStallBounds{maxPending = 1} "stalling-network-outbox"
          (setupNode', getServerOutputs) <- recordServerOutputs setupNode
          let node =
                setupNode'
                  { hn = Network{broadcast = \_ -> atomically (readTMVar blocked)}
                  , networkOutbox = stalling
                  }
          void $
            primeWith
              [ ClientInput NewTx{transaction = aValidTx 1} -- gets through, then blocks
              , ClientInput NewTx{transaction = aValidTx 2} -- refused
              , ClientInput Close
              ]
              node
          withRunningHydraNode node $ do
            void . awaitRecorded getPostedTxs $ \case
              CloseTx{} -> True
              _ -> False
            outputs <- getServerOutputs
            outputs
              `shouldSatisfy` any
                ( \case
                    Right RejectedInputBecauseBroadcastStalled{} -> True
                    _ -> False
                )

    it "reports a stalled broadcast to clients, and its recovery" $
      -- The refusal is a message, so it only reaches clients connected when
      -- an input is refused. The condition is therefore also reported on its
      -- own, and again once it clears. A client connecting mid-stall learns
      -- of it from 'Greetings' instead (see 'Hydra.API.ServerSpec'), since
      -- even these outputs are only replayed on request.
      failAfter 60 $
        showLogsOnFailure "NodeSpec" $ \tracer -> do
          setupNode <- testHydraNode tracer aliceSk [bob, carol] cperiod inputsToOpenHead
          runToCompletion setupNode

          blocked <- newEmptyTMVarIO
          -- A short stall period, so the monitor reports within the test
          -- rather than after 'broadcastStallBounds'.
          stalling <- newOutbox broadcastStallBounds{noProgressFor = 0.1} "stalling-network-outbox"
          (node', getServerOutputs) <- recordServerOutputs setupNode
          let node =
                node'
                  { hn = Network{broadcast = \_ -> atomically (readTMVar blocked)}
                  , networkOutbox = stalling
                  }
          void $ primeWith [ClientInput NewTx{transaction = aValidTx 1}] node
          withRunningHydraNode node $ do
            void . awaitRecorded getServerOutputs $ \case
              Left ServerOutput.NetworkBroadcastStalled{} -> True
              _ -> False
            atomically $ putTMVar blocked ()
            void . awaitRecorded getServerOutputs $ \case
              Left ServerOutput.NetworkBroadcastResumed -> True
              _ -> False

  describe "checkHeadState" $ do
    let defaultEnv =
          Environment
            { party = alice
            , signingKey = aliceSk
            , otherParties = [bob]
            , contestationPeriod = defaultContestationPeriod
            , depositPeriod = defaultDepositPeriod
            , depositActivation = defaultDepositActivation
            , unsyncedPeriod = defaultUnsyncedPeriod
            , participants = deriveOnChainId <$> [alice, bob]
            , configuredPeers = ""
            }
        nodeState = inOpenState [alice, bob]

    it "accepts configuration consistent with HeadState" $
      showLogsOnFailure "NodeSpec" $ \tracer -> do
        checkHeadState tracer defaultEnv (headState nodeState) `shouldReturn` ()

    it "throws exception given contestation period differs" $
      showLogsOnFailure "NodeSpec" $ \tracer -> do
        let invalidPeriodEnv =
              defaultEnv{Environment.contestationPeriod = 42}
        checkHeadState tracer invalidPeriodEnv (headState nodeState)
          `shouldThrow` \(_ :: ParameterMismatch) -> True

    it "throws exception given deposit period differs" $
      showLogsOnFailure "NodeSpec" $ \tracer -> do
        let invalidPeriodEnv =
              defaultEnv{Environment.depositPeriod = 42}
        checkHeadState tracer invalidPeriodEnv (headState nodeState)
          `shouldThrow` \(_ :: ParameterMismatch) -> True

    it "throws exception given parties differ" $
      showLogsOnFailure "NodeSpec" $ \tracer -> do
        let invalidPeriodEnv = defaultEnv{otherParties = []}
        checkHeadState tracer invalidPeriodEnv (headState nodeState)
          `shouldThrow` \(_ :: ParameterMismatch) -> True

    it "log error given configuration mismatches head state" $ do
      logs <- newLabelledTVarIO "logs" []
      let invalidPeriodEnv = defaultEnv{otherParties = []}
          isContestationPeriodMismatch :: HydraNodeLog SimpleTx -> Bool
          isContestationPeriodMismatch = \case
            Misconfiguration{} -> True
            _ -> False

      checkHeadState (traceInTVar logs "NodeSpec") invalidPeriodEnv (headState nodeState)
        `catch` \(_ :: ParameterMismatch) -> pure ()

      entries <- fmap Logging.message <$> readTVarIO logs
      entries `shouldSatisfy` any isContestationPeriodMismatch

-- | Add given list of inputs to the 'InputQueue'. A preceding 'Tick' is enqueued
-- to advance the chain slot and ensure the 'NodeState' is in sync. This is
-- returning the node to allow for chaining with 'runToCompletion'.
primeWith :: MonadSTM m => [Input tx] -> HydraNode tx m -> m (HydraNode tx m)
primeWith inputs node@HydraNode{inputQueue = InputQueue{enqueue}} = do
  forM_ inputs enqueue
  pure node

-- | A preceding 'Tick' is enqueued to advance the chain slot and ensure the 'NodeState' is in sync. This is
-- returning the node to allow for chaining with 'runToCompletion'.
primeWithTime :: MonadSTM m => HydraNode SimpleTx m -> m (HydraNode SimpleTx m)
primeWithTime node@HydraNode{inputQueue = InputQueue{enqueue}, nodeStateHandler = NodeStateHandler{queryNodeState}} = do
  knownChainTime <- currentChainTime . chainPointTime <$> atomically queryNodeState
  knownChainSlot <- currentSlot . chainPointTime <$> atomically queryNodeState
  let chainSlot = knownChainSlot + 1
      chainTime = addUTCTime 1 knownChainTime
      tick = ChainInput $ Tick chainTime chainSlot
  enqueue tick
  pure node

-- | Convert a 'DraftHydraNode' to a 'HydraNode' by providing mock implementations.
notConnect :: MonadThrow m => DraftHydraNode tx m -> m (HydraNode tx m)
notConnect =
  connect mockChain mockNetwork mockServer

mockServer :: Monad m => Server tx m
mockServer =
  Server
    { sendMessage = \_ -> pure ()
    }

mockNetwork :: Monad m => Network m (Message tx)
mockNetwork =
  Network{broadcast = \_ -> pure ()}

mockChain :: MonadThrow m => Chain tx m
mockChain =
  Chain
    { postTx = \_ -> pure ()
    , draftDepositTx = \_ _ _ _ _ _ -> failure "mockChain: unexpected draftDepositTx"
    , submitTx = \_ -> failure "mockChain: unexpected submitTx"
    }

mockSink :: Monad m => EventSink a m
mockSink = mkEventSink (const $ pure ())

mockEventStore :: forall a m. Monad m => [a] -> EventStore a m
mockEventStore events =
  EventStore{eventSource, eventSink, rotate}
 where
  eventSource = mockSource events

  eventSink :: EventSink a m
  eventSink = mockSink

  rotate :: LogId -> a -> m ()
  rotate = const . const $ pure ()

mockSource :: Monad m => [a] -> EventSource a m
mockSource events =
  EventSource
    { sourceEvents = yieldMany events
    }

createRecordingSink :: IO (EventSink a IO, IO [a])
createRecordingSink = do
  (putEvent, getAll) <- messageRecorder
  pure (mkEventSink putEvent, getAll)

createMockEventStore :: MonadLabelledSTM m => m (EventStore a m)
createMockEventStore = fst <$> createMockEventStoreWithReader

-- | Like 'createMockEventStore', but also returns a direct reader of the
-- stored events. The 'EventSource' conduit needs 'MonadUnliftIO' to run
-- ('getEvents'), which IOSim does not provide — the reader gives IOSim-based
-- tests (e.g. a node restart in 'Hydra.Model') access to the events anyway.
createMockEventStoreWithReader :: MonadLabelledSTM m => m (EventStore a m, m [a])
createMockEventStoreWithReader = do
  tvar <- newLabelledTVarIO "in-memory-source-sink" []
  let source =
        EventSource
          { sourceEvents = do
              es <- lift . lift $ readTVarIO tvar
              yieldMany es
          }
      sink =
        mkEventSink
          ( \x ->
              atomically $ modifyTVar tvar (<> [x])
          )
      rotate _ checkpoint = atomically $ writeTVar tvar [checkpoint]
  pure (EventStore source sink rotate, readTVarIO tvar)

-- | Synthetic inputs that simulate a head opening. The head will be empty
-- though and this test hardness can not reliably simulate deposits. Use
-- 'aValidTx' to create utxos out of thin air instead.
--
-- Explanation why we can't just emualte OnDepositTx and OnIncrementTx here:
-- While the deposit will be seen as finalized, there is no ConfirmedSnapshot
-- here that could be adopted and thus the confirmed utxo (legder state).
inputsToOpenHead :: [Input SimpleTx]
inputsToOpenHead =
  [ observationInput $ OnInitTx testHeadId testHeadSeed headParameters participants
  ]
 where
  parties = [alice, bob, carol]
  headParameters = HeadParameters cperiod defaultDepositPeriod parties
  participants = deriveOnChainId <$> parties

observationInput :: OnChainTx SimpleTx -> Input SimpleTx
observationInput observedTx =
  ChainInput
    { chainEvent =
        Observation
          { observedTx
          , newChainState = 0
          }
    }

runToCompletion ::
  IsChainState tx =>
  HydraNode tx IO ->
  IO ()
runToCompletion node@HydraNode{inputQueue = InputQueue{isEmpty}, nodeStateHandler = NodeStateHandler{queryNodeState}} = go
 where
  go =
    unlessM isEmpty $ do
      knownChainTime <- currentChainTime . chainPointTime <$> atomically queryNodeState
      let nextChainTime = addUTCTime 1 knownChainTime
      stepHydraNode nextChainTime node
      -- Network effects are handed off to the node's outbox, which only runs
      -- under 'withNetworkOutbox'. Drive it here so tests stepping the node
      -- by hand stay synchronous and their assertions deterministic.
      drainOutbox (networkOutbox node)
      go

-- | Creates a full 'HydraNode' with given parameters and primed 'Input's. Note
-- that this node is 'notConnect'ed to any components.
testHydraNode ::
  (MonadTime m, MonadDelay m, MonadAsync m, MonadLabelledSTM m, MonadThrow m, MonadUnliftIO m) =>
  Tracer m (HydraNodeLog SimpleTx) ->
  Secret (SigningKey HydraKey) ->
  [Party] ->
  ContestationPeriod ->
  [Input SimpleTx] ->
  m (HydraNode SimpleTx m)
testHydraNode tracer signingKey otherParties contestationPeriod inputs = do
  let eventStore :: Monad m => EventStore (StateEvent SimpleTx) m
      eventStore = mockEventStore []
  hydrate tracer env simpleLedger 0 eventStore []
    >>= notConnect
    >>= primeWithTime
    >>= primeWith inputs
 where
  env =
    Environment
      { party
      , signingKey
      , otherParties
      , contestationPeriod
      , depositPeriod = defaultDepositPeriod
      , depositActivation = defaultDepositActivation
      , unsyncedPeriod = defaultUnsyncedPeriodFor contestationPeriod
      , participants
      , configuredPeers = ""
      }

  party = deriveParty signingKey

  -- NOTE: We use the hydra-keys as on-chain identities directly. This is fine
  -- as this is a simulated network.
  participants = deriveOnChainId <$> (party : otherParties)

-- | A lot shorter than the real world ttl which requires to be long to overcome
-- some longer chain observation delays, but would just make tests longer.
testTTL :: TTL
testTTL = 5

recordNetwork :: HydraNode tx IO -> IO (HydraNode tx IO, IO [Message tx])
recordNetwork node = do
  (record, query) <- messageRecorder
  pure (node{hn = Network{broadcast = record}}, query)

-- | Record every 'postTx' call, in the shape of 'recordNetwork'. 'mockChain'
-- discards them, so tests asserting on 'OnChainEffect's have nothing to look
-- at otherwise.
recordChain :: HydraNode tx IO -> IO (HydraNode tx IO, IO [PostChainTx tx])
recordChain node = do
  (record, query) <- messageRecorder
  pure (node{oc = mockChain{postTx = record}}, query)

-- | Drive the node like 'runHydraNode' does, but on a background thread and
-- using the node's own notion of chain time the way 'runToCompletion' does.
-- Nodes built here start at 'initialChainTime', so driving them with the wall
-- clock would leave them permanently out of sync.
withRunningHydraNode :: IsChainState tx => HydraNode tx IO -> IO a -> IO a
withRunningHydraNode node action =
  raceLabelled ("run-hydra-node", withNetworkOutbox node (forever step)) ("test-body", action)
    >>= either (const (failure "hydra node loop exited")) pure
 where
  HydraNode{nodeStateHandler = NodeStateHandler{queryNodeState}} = node

  step = do
    knownChainTime <- currentChainTime . chainPointTime <$> atomically queryNodeState
    stepHydraNode (addUTCTime 1 knownChainTime) node

-- | Wait for a recorder (see 'messageRecorder') to hold a matching item,
-- failing with everything recorded so far so a wedged node names the effect it
-- never produced instead of just timing out.
awaitRecorded :: (HasCallStack, Show a) => IO [a] -> (a -> Bool) -> IO a
awaitRecorded query p =
  -- Allow for a loaded runner pausing background threads between polls.
  timeout 30 go >>= \case
    Just a -> pure a
    Nothing -> do
      seen <- query
      failure $ "awaitRecorded: no match, recorded: " <> show seen
 where
  go =
    query >>= \items ->
      case filter p items of
        (a : _) -> pure a
        [] -> threadDelay 0.05 >> go

recordServerOutputs :: IsChainState tx => HydraNode tx IO -> IO (HydraNode tx IO, IO [Either (ServerOutput tx) (ClientMessage tx)])
recordServerOutputs node = do
  (record, query) <- messageRecorder
  mSeenSnapshotVar <- newTVarIO Nothing
  let apiSink =
        mkEventSink
          ( \event -> do
              mSeenSnapshot <- readTVarIO mSeenSnapshotVar
              atomically $ writeTVar mSeenSnapshotVar (updateSeenSnapshot mSeenSnapshot (stateChanged event))
              case mkTimedServerOutputFromStateEvent mSeenSnapshot event of
                Nothing -> pure ()
                Just TimedServerOutput{output} -> record $ Left output
          )
  pure
    ( node{eventSinks = apiSink : eventSinks node, server = Server{sendMessage = record . Right}}
    , query
    )

messageRecorder :: IO (msg -> IO (), IO [msg])
messageRecorder = do
  ref <- newIORef []
  pure (appendMsg ref, readIORef ref)
 where
  appendMsg :: IORef [msg] -> msg -> IO ()
  appendMsg ref x = atomicModifyIORef' ref $ \old -> (old <> [x], ())

throwExceptionOnPostTx ::
  IsChainState tx =>
  PostTxError tx ->
  HydraNode tx IO ->
  IO (HydraNode tx IO)
throwExceptionOnPostTx exception node =
  pure
    node
      { oc =
          Chain
            { postTx = \_ -> throwIO exception
            , draftDepositTx = \_ -> error "draftDepositTx not implemented"
            , submitTx = \_ -> error "submitTx not implemented"
            }
      }

-- | A minimal deposit for exercising the 'DepositHistory' functions; the
-- 'Integer' distinguishes deposits by their deposited UTxO.
testDeposit :: Integer -> Deposit SimpleTx
testDeposit i =
  Deposit
    { headId = testHeadId
    , deposited = utxoRefs [i]
    , created = initialChainTime
    , deadline = initialChainTime
    , status = Active
    }

writeRosterKey :: Api.HasTextEnvelope key => FilePath -> key -> IO ()
writeRosterKey path key = Api.writeFileTextEnvelope (Api.File path) Nothing key >>= either (fail . show) pure
