{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Hydra.NodeSpec where

import Data.Secret (Secret)
import Hydra.Prelude hiding (label)
import Test.Hydra.Prelude

import Conduit (MonadUnliftIO, yieldMany)
import Control.Concurrent.Class.MonadSTM (check, modifyTVar, newEmptyTMVarIO, newTVarIO, putTMVar, readTMVar, readTVarIO, writeTVar)
import Control.Concurrent.PersistentQueue (newPersistentQueue, writePersistentQueue)
import Control.Monad.Class.MonadAsync (wait)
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
import Hydra.Agda.OffChainReference qualified as Agda
import Hydra.Cardano.Api (SigningKey)
import Hydra.Chain (Chain (..), ChainEvent (..), OnChainTx (..), PostChainTx (..), PostTxError (..))
import Hydra.Chain.ChainState (ChainSlot (..), IsChainState (..))
import Hydra.HeadLogic (Input (..), StateChanged (..), TTL)
import Hydra.HeadLogic.StateEvent (StateEvent (..))
import Hydra.HeadLogicSpec (hasEffectSatisfying, inClosedState, inOpenState, receiveMessage, receiveMessageFrom, testSnapshot)
import Hydra.Ledger (ValidationError (..))
import Hydra.Ledger.Simple (SimpleChainState (..), SimpleTx (..), simpleLedger)
import Hydra.Network (Network (..), StallReason (..))
import Hydra.Network qualified as Network
import Hydra.Network.Message (Message (..), NetworkEvent (..))
import Hydra.Network.Policy (PolicyFingerprint (..), PolicyLog (..), agreementRound, agreementStatus, newPolicyAgreement)
import Hydra.Node (
  DraftHydraNode,
  HydraNode (..),
  HydraNodeLog (..),
  NodeStateHandler (..),
  PolicyBindingException (..),
  broadcastStallBounds,
  checkHeadState,
  connect,
  hydrate,
  monitorBroadcast,
  stepHydraNode,
  withNetworkOutbox,
 )
import Hydra.Node qualified as Node (DraftHydraNode (userValidation), filterDepositPolicyEffects, processNextInput, wireClientInput)
import Hydra.Node.Environment as Environment
import Hydra.Node.HeadLogic qualified as Head
import Hydra.Node.InputQueue (InputQueue (..), Queued (queuedItem))
import Hydra.Node.Outbox (Outbox (..), StallBounds (..), newOutbox)
import Hydra.Node.ParameterMismatch (ParameterMismatch (..))
import Hydra.Node.State (ChainPointTime (..), Deposit (..), DepositStatus (..), NodeState (..), SyncedStatus (..), consumeDeposit, depositRetentionHorizon, initNodeState, initialChainTime, pendingDeposits, recordDeposit, requireFreshChainObservation, rollbackDeposits, syncedStatus, trackedFromPending)
import Hydra.Node.Stats qualified as Stats
import Hydra.Node.UnsyncedPeriod (defaultUnsyncedPeriodFor)
import Hydra.Options (defaultContestationPeriod, defaultDepositActivation, defaultDepositPeriod, defaultUnsyncedPeriod)
import Hydra.Tx.ContestationPeriod (ContestationPeriod (..))
import Hydra.Tx.Crypto (HydraKey, sign)
import Hydra.Tx.DepositPeriod (DepositPeriod (..))
import Hydra.Tx.HeadId (HeadId (..))
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.Party (Party, deriveParty)
import Hydra.Tx.Snapshot qualified as Snapshot
import Hydra.UserValidationRules (PolicyViolation (..), UserValidation (..))
import System.FilePath ((</>))
import Test.Hydra.HeadLogic.Outcome (genStateChanged)
import Test.Hydra.HeadLogic.StateEvent (genStateEvent)
import Test.Hydra.Ledger (utxoValidationWith)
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
import Test.Hydra.Tx.Gen ()
import Test.QuickCheck (classify, counterexample, elements, forAllBlind, forAllShrink, forAllShrinkBlind, idempotentIOProperty, listOf, listOf1, resize, (==>))
import Test.Util (isStrictlyMonotonic)

spec :: Spec
spec = parallel $ do
  describe "Init policy agreement" $ do
    it "refuses missing or mismatched policies and requires a new client request after agreement" $ failAfter 5 $ do
      (node, posts, outputs) <- policyGatedNode (Just initPolicy)
      enqueue (inputQueue node) $ ClientInput Init
      runToCompletion node
      posts `shouldReturn` []
      outputs `shouldReturn` [Right $ InitRejectedByPolicy (Just initPolicy) (sort [bob, carol]) []]
      atomically $ writeTVar (agreementStatus $ policyAgreement node) $ PolicyAgreementPending (Just initPolicy) [] [(bob, Nothing)]
      enqueue (inputQueue node) $ ClientInput Init
      runToCompletion node
      posts `shouldReturn` []
      outputs
        `shouldReturn` [ Right $ InitRejectedByPolicy (Just initPolicy) (sort [bob, carol]) []
                       , Right $ InitRejectedByPolicy (Just initPolicy) [] [(bob, Nothing)]
                       ]
      atomically $ writeTVar (agreementStatus $ policyAgreement node) $ PolicyAgreementReached (Just initPolicy)
      -- Fixing the settings alone must not submit a rejected Init.
      primeWithTime node >>= runToCompletion
      posts `shouldReturn` []
      enqueue (inputQueue node) $ ClientInput Init
      runToCompletion node
      posts `shouldReturn` [InitTx node.env.participants (mkHeadParameters $ env node)]

    it "discards a rejected API request and rechecks agreement before runtime submission" $ failAfter 5 $ do
      draft <- hydrate nullTracer testEnvironment simpleLedger 0 (mockEventStore []) []
      agreement <- newPolicyAgreement alice [bob] (Just initPolicy)
      connected <- connect mockChain mockNetwork agreement mockServer draft
      primeWithTime connected >>= runToCompletion
      (recordingChain, posts) <- recordChain connected
      (node, outputs) <- recordServerOutputs recordingChain
      let submit = Node.wireClientInput agreement draft (server node) Init
          answer roundNumber status = atomically $ do
            currentRound <- readTVar $ agreementRound agreement
            check $ currentRound >= roundNumber
            writeTVar (agreementStatus agreement) status
          mismatch = PolicyAgreementPending (Just initPolicy) [] [(bob, Nothing)]
      withAsyncLabelled ("mismatched-policy", answer 1 mismatch) $ const submit
      outputs `shouldReturn` [Right $ InitRejectedByPolicy (Just initPolicy) [] [(bob, Nothing)]]
      isEmpty (inputQueue node) `shouldReturn` True
      atomically $ writeTVar (agreementStatus agreement) $ PolicyAgreementReached (Just initPolicy)
      primeWithTime node >>= runToCompletion
      posts `shouldReturn` []
      -- The node may finish syncing while the API checks the settings.
      -- That must not allow Init to skip the check.
      synchronized <- atomically $ queryNodeState $ nodeStateHandler node
      atomically $ modifyNodeState (nodeStateHandler node) $ \current cached -> ((), requireFreshChainObservation current, cached)
      withAsyncLabelled ("fresh-init-check", submit) $ \request -> do
        atomically $ readTVar (agreementRound agreement) >>= check . (>= 2)
        isEmpty (inputQueue node) `shouldReturn` True
        atomically $ modifyNodeState (nodeStateHandler node) $ \_ cached -> ((), synchronized, cached)
        answer 2 $ PolicyAgreementReached (Just initPolicy)
        wait request
      -- If a peer disagrees before the queued Init is processed, do not submit it.
      atomically $ writeTVar (agreementStatus agreement) mismatch
      runToCompletion node
      posts `shouldReturn` []

    it "reports missing and mismatched parties when Init times out" $ failAfter 5 $ do
      draft <- hydrate nullTracer testEnvironment simpleLedger 0 (mockEventStore []) []
      agreement <- newPolicyAgreement alice [bob, carol] (Just initPolicy)
      connected <- connect mockChain mockNetwork agreement mockServer draft
      primeWithTime connected >>= runToCompletion
      (recordingChain, posts) <- recordChain connected
      (node, outputs) <- recordServerOutputs recordingChain
      let submit = Node.wireClientInput agreement draft (server node) Init
          answer roundNumber status = atomically $ do
            currentRound <- readTVar $ agreementRound agreement
            check $ currentRound >= roundNumber
            writeTVar (agreementStatus agreement) status
          mismatch = PolicyAgreementPending (Just initPolicy) [bob] [(carol, Nothing)]
      withAsyncLabelled ("mismatched-policy", answer 1 mismatch) $ const submit
      outputs `shouldReturn` [Right $ InitRejectedByPolicy (Just initPolicy) [bob] [(carol, Nothing)]]
      isEmpty (inputQueue node) `shouldReturn` True
      atomically $
        writeTVar (agreementStatus agreement) $
          PolicyAgreementPending (Just initPolicy) [] [(carol, Nothing)]
      primeWithTime node >>= runToCompletion
      posts `shouldReturn` []

    it "agrees with the reference on Init admission" $ failAfter 5 $ do
      let completed = Head.aggregateNodeState (inClosedState [alice, bob, carol]) (HeadFannedOut testHeadId mempty 1)
          opened = inOpenState [alice, bob, carol]
      forM_ [False, True] $ \synced ->
        forM_ [(True, Nothing), (True, Just completed), (False, Just opened)] $ \(initializable, lifecycle) ->
          forM_ [False, True] $ \agreed -> do
            (node, posts, _) <- policyGatedNode (Just initPolicy)
            atomically $ do
              modifyNodeState (nodeStateHandler node) $ \current cached ->
                let lifecycleState = fromMaybe current lifecycle
                    ready = if synced then lifecycleState else requireFreshChainObservation lifecycleState
                 in ((), ready, cached)
              when agreed $ writeTVar (agreementStatus $ policyAgreement node) $ PolicyAgreementReached (Just initPolicy)
            enqueue (inputQueue node) $ ClientInput Init
            stepHydraNode initialChainTime node
            submitted <- not . null <$> posts
            submitted `shouldBe` Agda.initPolicyReadyRef synced initializable agreed

    it "also refuses Init when this node has no policy and its peers have not agreed" $ failAfter 5 $ do
      (node, posts, outputs) <- policyGatedNode Nothing
      enqueue (inputQueue node) $ ClientInput Init
      runToCompletion node
      posts `shouldReturn` []
      outputs `shouldReturn` [Right $ InitRejectedByPolicy Nothing (sort [bob, carol]) []]

    it "submits Init when all participants have no policy" $ failAfter 5 $ do
      (node, posts, _) <- policyGatedNode Nothing
      atomically $ writeTVar (agreementStatus $ policyAgreement node) $ PolicyAgreementReached Nothing
      enqueue (inputQueue node) $ ClientInput Init
      runToCompletion node
      posts `shouldReturn` [InitTx node.env.participants (mkHeadParameters $ env node)]

    it "observes an external Init and can close without policy agreement" $ failAfter 5 $ do
      (node, posts, _) <- policyGatedNode (Just initPolicy)
      enqueue (inputQueue node) $ ClientInput Init
      runToCompletion node
      forM_ inputsToOpenHead $ enqueue (inputQueue node)
      runToCompletion node
      current <- atomically $ queryNodeState $ nodeStateHandler node
      headState current `shouldSatisfy` \case Head.Open{} -> True; _ -> False
      enqueue (inputQueue node) $ ClientInput Close
      runToCompletion node
      posts >>= \case
        [CloseTx{}] -> pure ()
        other -> failure $ "expected only CloseTx, got " <> show other

  describe "runtime user validation" $ do
    it "carries a configured validator through connection into input processing" $ do
      draft <- hydrate nullTracer testEnvironment simpleLedger 0 (mockEventStore []) []
      let violation = MaxUTxOCountExceeded 2 1
          validation =
            UserValidation
              { validateTransaction = const $ Left violation
              , validateDeposit = \_ _ -> Right ()
              , utxoValidation = utxoValidationWith $ \_ _ -> error "transaction rejection must skip UTxO validation"
              }
      node <- notConnect draft{Node.userValidation = Just validation}
      let openNode = inOpenState [alice, bob, carol]
          tx = aValidTx 42
      atomically $ modifyNodeState (nodeStateHandler node) $ \_ _ -> ((), openNode, Nothing)
      outcome <- atomically $ Node.processNextInput node (ClientInput $ NewTx tx) initialChainTime
      outcome
        `shouldBe` Head.Continue
          [Head.TxInvalid testHeadId mempty tx (PolicyValidationError violation)]
          []
      atomically (queryNodeState $ nodeStateHandler node) `shouldReturn` openNode

    it "reports a rejected deposit once across repeated ticks and keeps it recoverable" $ do
      draft <- hydrate nullTracer testEnvironment{depositActivation = DepositPeriod 0, depositPeriod = DepositPeriod 0} simpleLedger 0 (mockEventStore []) []
      let violation = MaxUTxOCountExceeded 2 1
          validation =
            UserValidation
              { validateTransaction = const $ Right ()
              , validateDeposit = \_ _ -> Left violation
              , utxoValidation = utxoValidationWith $ \_ _ -> Right ()
              }
          now = addUTCTime 1000 initialChainTime
          deposit = Deposit testHeadId (utxoRefs [7]) initialChainTime (addUTCTime 3600 initialChainTime) Active mempty
          openNode = recordDeposit 0 7 deposit $ inOpenState [alice, bob, carol]
      node <- notConnect draft{Node.userValidation = Just validation}
      atomically $ modifyNodeState (nodeStateHandler node) $ \_ _ -> ((), openNode, Nothing)
      firstAttempt <- atomically $ Node.processNextInput node (ChainInput $ Tick now 1) now
      repeatedAttempt <- atomically $ Node.processNextInput node (ChainInput $ Tick now 2) now
      firstAttempt `shouldBe` Head.Continue [TickObserved 1 now] [Head.ClientEffect $ DepositRejectedByPolicy testHeadId 1 7 violation]
      repeatedAttempt `shouldBe` Head.Continue [TickObserved 2 now] []
      retained <- atomically $ queryNodeState $ nodeStateHandler node
      Map.lookup 7 (pendingDeposits retained) `shouldBe` Just deposit
      let afterDeadline = addUTCTime 3601 initialChainTime
      void $ atomically $ Node.processNextInput node (ChainInput $ Tick afterDeadline 3601) afterDeadline
      recovered <- atomically $ Node.processNextInput node (ClientInput $ Recover 7) afterDeadline
      recovered `hasEffectSatisfying` \case Head.OnChainEffect RecoverTx{} -> True; _ -> False

  describe "deposit policy notifications" $ do
    it "agrees with the reference for first, repeated and changed rejections" $
      forM_ [(previous, current, sameReason) | previous <- [Nothing, Just 0, Just 1], current <- [0, 1], sameReason <- [False, True]] $ \(previous, current, sameReason) -> do
        let withDeposit = (inOpenState [alice, bob, carol]){deposits = trackedFromPending $ Map.singleton 7 $ Deposit testHeadId (utxoRefs [3]) initialChainTime (addUTCTime 3600 initialChainTime) Active mempty}
            reason = MaxUTxOCountExceeded 2 1
            oldReason = if sameReason then reason else MaxUTxOCountExceeded 3 1
            cache = maybe mempty (\number -> Map.singleton (testHeadId, 7) (fromInteger number, oldReason)) previous
            notification = Head.ClientEffect $ ServerOutput.DepositRejectedByPolicy testHeadId (fromInteger current) 7 reason
            (outcome, _) = Node.filterDepositPolicyEffects withDeposit (Head.Continue [] [notification]) cache
            expected = [notification | Agda.depositPolicyNoticeRef previous current sameReason]
        outcome `shouldBe` Head.Continue [] expected

    it "forgets a deposit removed by recovery or rollback and reports it if observed again" $ do
      let withDeposit = (inOpenState [alice, bob, carol]){deposits = trackedFromPending $ Map.singleton 7 $ Deposit testHeadId (utxoRefs [3]) initialChainTime (addUTCTime 3600 initialChainTime) Active mempty}
          notification = Head.ClientEffect $ ServerOutput.DepositRejectedByPolicy testHeadId 1 7 (MaxUTxOCountExceeded 2 1)
          emitted = Head.Continue [] [notification]
          (_, cached) = Node.filterDepositPolicyEffects withDeposit emitted mempty
          (_, cleared) = Node.filterDepositPolicyEffects withDeposit{deposits = mempty} (Head.Continue [] []) cached
      cleared `shouldBe` mempty
      fst (Node.filterDepositPolicyEffects withDeposit emitted cleared) `shouldBe` emitted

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
    describe "policy on restart" $ do
      let policy = PolicyFingerprint $ Text.replicate 64 "a"
          otherPolicy = PolicyFingerprint $ Text.replicate 64 "b"
          otherHeadId = UnsafeHeadId "other-head"
          opened = HeadOpened (mkHeadParameters testEnvironment) 0 testHeadId testHeadSeed [alice, bob, carol]
          boundEvents = [opened, HeadPolicyBound testHeadId policy]
          boundOpen = foldl' Head.aggregateNodeState (initNodeState 0) boundEvents
          boundClosed = Head.aggregateNodeState boundOpen (HeadClosed testHeadId 0 0 initialChainTime)
          boundPartialFanout = Head.aggregateNodeState boundClosed (HeadPartialFannedOut testHeadId (utxoRefs [1]) (utxoRefs [2]) 1 Head.AutoDrain)
          restart :: Maybe PolicyFingerprint -> [StateChanged SimpleTx] -> IO (NodeState SimpleTx)
          restart configuredPolicy changes = do
            let events = zipWith (\i change -> StateEvent i change initialChainTime) [0 ..] changes
            HydraNode{nodeStateHandler = NodeStateHandler{queryNodeState}} <-
              hydrate nullTracer testEnvironment{configuredPolicy} simpleLedger 0 (mockEventStore events) []
                >>= notConnect
            atomically queryNodeState

      it "binds the configured policy only when accepting a new Head" $ do
        let env = testEnvironment{configuredPolicy = Just policy}
            input = ChainInput $ Observation (OnInitTx testHeadId testHeadSeed (mkHeadParameters env) env.participants) 0
            outcome = Head.update env simpleLedger initialChainTime (initNodeState 0) input
        outcome `shouldBe` Head.Continue boundEvents []

      forM_ [("without a policy", Nothing), ("with a policy", Just policy)] $ \(label, configured) ->
        it ("restarts an unbound Head " <> label <> " and leaves it unbound") $ do
          restoredState <- restart configured [opened]
          Head.headIdOf (headState restoredState) `shouldBe` Just testHeadId
          headPolicies restoredState `shouldBe` Nothing

      it "restarts a bound Head with the matching policy and HeadId" $ do
        restoredState <- restart (Just policy) boundEvents
        Head.headIdOf (headState restoredState) `shouldBe` Just testHeadId
        headPolicies restoredState `shouldBe` Just (testHeadId, policy)

      it "clears the policy binding when fanout completes" $ do
        forM_ [boundClosed, boundPartialFanout] $ \bound -> do
          let completed = Head.aggregateNodeState bound (HeadFannedOut testHeadId mempty 1)
          Head.headIdOf (headState completed) `shouldBe` Just testHeadId
          headPolicies completed `shouldBe` Nothing

      it "preserves the binding through synchronization changes" $ do
        let events :: [StateChanged SimpleTx]
            events = [Head.NodeSynced 1 initialChainTime 0, Head.NodeUnsynced 2 initialChainTime 60]
        headPolicies (foldl' Head.aggregateNodeState boundOpen events) `shouldBe` Just (testHeadId, policy)

      it "binds a new policy when a different Head opens after finalization" $ do
        let completed = Head.aggregateNodeState boundClosed (HeadFannedOut testHeadId mempty 1)
            env = testEnvironment{configuredPolicy = Just otherPolicy}
            input = ChainInput $ Observation (OnInitTx otherHeadId testHeadSeed (mkHeadParameters env) env.participants) 2
            next = Head.aggregateState completed $ Head.update env simpleLedger initialChainTime completed input
        Head.headIdOf next.headState `shouldBe` Just otherHeadId
        headPolicies next `shouldBe` Just (otherHeadId, otherPolicy)

      it "clears stale bindings in old idle checkpoints" $ do
        let idle = (initNodeState 0){headPolicies = Just (testHeadId, policy)}
        restored <- restart Nothing [Checkpoint idle]
        headPolicies restored `shouldBe` Nothing

      it "restarts after fanout and keeps pending deposits recoverable" $ do
        now <- getCurrentTime
        let deposited = utxoRefs [42]
            deadline = addUTCTime 7200 now
            deposit = Deposit testHeadId deposited now deadline Inactive mempty
            bound = recordDeposit 0 42 deposit boundClosed
            fanout = HeadFannedOut testHeadId mempty 1
            completed = Head.aggregateNodeState bound fanout
            -- Older checkpoints retain the completed Head's policy binding.
            oldCheckpoint = Checkpoint completed{headPolicies = Just (testHeadId, policy)}
        forM_ [[Checkpoint bound, fanout], [Checkpoint completed], [oldCheckpoint]] $ \persisted ->
          forM_ [Nothing, Just policy, Just otherPolicy] $ \configured -> do
            restored <- restart configured persisted
            Head.headIdOf (headState restored) `shouldBe` Just testHeadId
            headPolicies restored `shouldBe` Nothing
            pendingDeposits restored `shouldBe` Map.singleton 42 deposit
            let afterDeadline = addUTCTime 1 deadline
                synced = Head.aggregateNodeState restored (Head.NodeSynced 7201 afterDeadline 0)
            Head.update testEnvironment{configuredPolicy = configured} simpleLedger afterDeadline synced (ClientInput $ Recover 42)
              `hasEffectSatisfying` \case
                Head.OnChainEffect{postChainTx = RecoverTx{headId, recoverTxId, recoverUTxO}} ->
                  headId == testHeadId && recoverTxId == 42 && recoverUTxO == deposited
                _ -> False

      it "keeps the binding while the Head is open, closed, or partially fanned out" $ do
        Head.aggregateNodeState boundOpen (HeadFannedOut testHeadId mempty 1) `shouldBe` boundOpen
        forM_ [boundOpen, boundClosed, boundPartialFanout] $ \bound -> do
          Head.aggregateNodeState bound (HeadFannedOut otherHeadId mempty 1) `shouldBe` bound
          restored <- restart (Just policy) [Checkpoint bound]
          headPolicies restored `shouldBe` Just (testHeadId, policy)
          forM_ [Nothing, Just otherPolicy] $ \configured ->
            restart configured [Checkpoint bound] `shouldThrow` \case
              HeadPolicyMismatch boundHeadId expected actual ->
                boundHeadId == testHeadId && expected == policy && actual == configured
              _ -> False

      forM_ [("missing", Nothing), ("different", Just otherPolicy)] $ \(label, configured) ->
        it ("rejects restarting a bound Head with a " <> label <> " policy") $
          restart configured boundEvents `shouldThrow` \case
            HeadPolicyMismatch boundHeadId expected actual ->
              boundHeadId == testHeadId && expected == policy && actual == configured
            _ -> False

      it "rejects a matching policy bound to a different HeadId" $ do
        restoredState <- restart (Just policy) boundEvents
        let checkpoint = Checkpoint restoredState{headPolicies = Just (otherHeadId, policy)}
        restart (Just policy) [checkpoint] `shouldThrow` \case
          PolicyHeadMismatch boundHeadId recoveredHeadId ->
            boundHeadId == otherHeadId && recoveredHeadId == Just testHeadId
          _ -> False

      it "rejects a policy binding when no HeadId is recovered" $
        restart (Just policy) [HeadPolicyBound testHeadId policy] `shouldThrow` \case
          PolicyHeadMismatch boundHeadId recoveredHeadId ->
            boundHeadId == testHeadId && isNothing recoveredHeadId
          _ -> False

    around setupHydrate $ do
      it "waits for a fresh clock after restoring an old rollback clock" $ \testHydrate -> do
        now <- getCurrentTime
        let synced = Head.aggregateNodeState (initNodeState 0) $ Head.NodeSynced 105 (addUTCTime 10 now) 0
            mismatched = synced{chainPointTime = ChainPointTime 80 (addUTCTime 10 now) 0}
            histories =
              [ [Head.NodeSynced 105 (addUTCTime 10 now) 0, Head.ChainRolledBack 80]
              , [Checkpoint mismatched]
              ]
        forM_ histories $ \changes -> do
          let events = zipWith (\i change -> StateEvent i change now) [0 ..] changes
          node@HydraNode{nodeStateHandler = NodeStateHandler{queryNodeState}} <-
            testHydrate (mockEventStore events) [] >>= notConnect
          restored <- atomically queryNodeState
          syncedStatus restored `shouldBe` CatchingUp
          void $ primeWith [ChainInput Tick{chainPoint = 95, chainTime = now}] node
          stepHydraNode now node
          fresh <- atomically queryNodeState
          syncedStatus fresh `shouldBe` InSync
          currentSlot (chainPointTime fresh) `shouldBe` 95
          currentChainTime (chainPointTime fresh) `shouldBe` now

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
              >>= primeWithTime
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
            , configuredPolicy = Nothing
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

initPolicy :: PolicyFingerprint
initPolicy = PolicyFingerprint $ Text.replicate 64 "a"

policyGatedNode :: Maybe PolicyFingerprint -> IO (HydraNode SimpleTx IO, IO [PostChainTx SimpleTx], IO [Either (ServerOutput SimpleTx) (ClientMessage SimpleTx)])
policyGatedNode fingerprint = do
  agreement <- newPolicyAgreement alice [bob, carol] fingerprint
  node <- testHydraNode nullTracer aliceSk [bob, carol] cperiod []
  runToCompletion node
  (recordingChain, posts) <- recordChain node{policyAgreement = agreement}
  (recordingNode, outputs) <- recordServerOutputs recordingChain
  pure (recordingNode, posts, outputs)

-- | Queue these inputs so the test can process them with 'runToCompletion'.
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
notConnect :: (MonadThrow m, MonadLabelledSTM m) => DraftHydraNode tx m -> m (HydraNode tx m)
notConnect draft = do
  agreement <- newPolicyAgreement alice [] Nothing
  connect mockChain mockNetwork agreement mockServer draft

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
    , checkNonADAAssets = \_ -> error "mockChain: unexpected checkNonADAAssets"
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
      , configuredPolicy = Nothing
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
            , checkNonADAAssets = \_ -> error "checkNonADAAssets not implemented"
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
    , depositSigners = mempty
    }
