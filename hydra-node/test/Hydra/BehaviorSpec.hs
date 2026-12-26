{-# LANGUAGE DuplicateRecordFields #-}

module Hydra.BehaviorSpec where

import Data.Maybe (fromJust)
import Data.Secret (Secret)
import Hydra.Node.ActivationDelay qualified as ActivationDelay
import Hydra.Prelude
import Test.Hydra.Prelude hiding (shouldBe, shouldNotBe, shouldReturn, shouldSatisfy)

import Control.Concurrent.Class.MonadSTM (
  modifyTVar,
  modifyTVar',
  newTVarIO,
  readTQueue,
  readTVarIO,
  retry,
  stateTVar,
  writeTQueue,
  writeTVar,
 )
import Control.Monad.Class.MonadAsync (async, cancel, forConcurrently)
import Control.Monad.IOSim (IOSim, runSimTrace, selectTraceEventsDynamic)
import Control.Tracer.JSON (Tracer)
import Data.EventSource (getEventId, mkEventSink, putEventsToSinks)
import Data.EventSource.Rotation (EventStore (..))
import Data.List.NonEmpty qualified as NE
import Hydra.API.ClientInput
import Hydra.API.Server (Server (..), mkTimedServerOutputFromStateEvent, updateSeenSnapshot)
import Hydra.API.ServerOutput (ClientMessage (..), DecommitInvalidReason (..), ServerOutput (..), TimedServerOutput (..))
import Hydra.Cardano.Api (SigningKey)
import Hydra.Chain (
  Chain (..),
  ChainEvent (..),
  OnChainTx (..),
  PostChainTx (..),
  initHistory,
 )
import Hydra.Chain.ChainState (ChainSlot (ChainSlot), ChainStateType, IsChainState, chainStatePoint, chainStateSlot)
import Hydra.Chain.Direct.Handlers (LocalChainState, getLatest, newLocalChainState, pushNew, rollback)
import Hydra.HeadLogic (CoordinatedHeadState (..), Effect (..), HeadState (..), Input (..), OpenState (..), aggregateChainStateHistory, aggregateNodeState)
import Hydra.HeadLogic.StateEvent (StateEvent (..))
import Hydra.HeadLogicSpec (testSnapshot)
import Hydra.Ledger (Ledger)
import Hydra.Ledger.Simple (SimpleChainState (..), SimpleTx (..), simpleLedger)
import Hydra.Network (Network (..))
import Hydra.Network.Message (Message (..))
import Hydra.Node (
  DraftHydraNode (..),
  HydraNode (..),
  HydraNodeLog (..),
  NodeStateHandler (..),
  broadcastStallBounds,
  connect,
  createNodeStateHandler,
  defaultTxTTL,
  mkNetworkInput,
  queryNodeState,
  runHydraNode,
  waitDelay,
 )
import Hydra.Node.Environment (Environment (..))
import Hydra.Node.InputQueue (InputQueue (enqueue), createInputQueue)
import Hydra.Node.Outbox (newOutbox)
import Hydra.Node.State (NodeState (..), initNodeState)
import Hydra.Node.UnsyncedPeriod (defaultUnsyncedPeriodFor)
import Hydra.NodeSpec (createMockEventStore)
import Hydra.Options (defaultContestationPeriod, defaultDepositActivation, defaultDepositPeriod)
import Hydra.Tx (HeadId)
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.ContestationPeriod (ContestationPeriod)
import Hydra.Tx.ContestationPeriod qualified as CP
import Hydra.Tx.Crypto (HydraKey, aggregate, getVerificationKey, sign)
import Hydra.Tx.DepositPeriod (DepositPeriod (..))
import Hydra.Tx.DepositPeriod qualified as DP
import Hydra.Tx.IsTx (IsTx (..), combinedUTxO)
import Hydra.Tx.Party (Party (..), deriveParty)
import Hydra.Tx.Snapshot (ConfirmedSnapshot, Snapshot (..), SnapshotNumber, confirmedSignatures, getSnapshot)
import Test.Hydra.Ledger (nextChainSlot)
import Test.Hydra.Ledger.Simple (aValidTx, utxoRef, utxoRefs)
import Test.Hydra.Tx.Fixture (
  alice,
  aliceSk,
  bob,
  bobSk,
  carol,
  carolSk,
  deriveOnChainId,
  testHeadId,
  testHeadSeed,
 )
import Test.QuickCheck (chooseEnum, counterexample, forAll, getNegative, ioProperty)
import Test.Util (
  shouldBe,
  shouldRunInSim,
  shouldSatisfy,
  traceInIOSim,
 )

spec :: Spec
spec = parallel $ do
  describe "Sanity tests of test suite" $ do
    it "does not delay for real" $
      -- If it works, it simulates a lot of time passing within 1 second
      failAfter 10 $
        shouldRunInSim $
          threadDelay 600

  describe "Single participant Head" $ do
    it "accepts Init command" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [] chain $ \n ->
            send n Init

    it "can close an open head" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [] chain $ \n1 -> do
            send n1 Init
            waitUntil [n1] $ HeadIsOpen testHeadId (fromList [alice])
            send n1 Close
            waitForNext n1 >>= assertHeadIsClosed

    it "does not fanout automatically" $ do
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [] chain $ \n1 -> do
            send n1 Init
            waitUntil [n1] $ HeadIsOpen testHeadId (fromList [alice])
            send n1 Close
            waitForNext n1 >>= assertHeadIsClosed
            waitUntil [n1] $ ReadyToFanout testHeadId
            nothingHappensFor n1 100000

    it "does finalize head after contestation period upon command" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [] chain $ \n1 -> do
            send n1 Init
            waitUntil [n1] $ HeadIsOpen testHeadId (fromList [alice])
            send n1 Close
            waitForNext n1 >>= assertHeadIsClosed
            waitUntil [n1] $ ReadyToFanout testHeadId
            send n1 Fanout
            waitUntil [n1] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = mempty}

  -- XXX: Restructure test suites as it makes more sense to speak about
  -- features rather than head structure
  describe "Two participant Head" $ do
    it "ignores head initialization of other head" $
      shouldRunInSim $
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [] chain $ \n1 ->
            withHydraNode bobSk [alice] chain $ \n2 -> do
              send n1 Init
              waitUntil [n1] $ HeadIsOpen testHeadId (fromList [alice])
              -- We expect bob to ignore alice's head which he is not part of
              -- although bob's configuration would includes alice as a
              -- peerconfigured)
              waitUntilMatch [n2] $ \case
                IgnoredHeadInitializing{headId, parties} ->
                  guard $ headId == testHeadId && parties == fromList [alice]
                _ -> Nothing

    it "outputs committed utxo when client requests it" $
      shouldRunInSim $
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [bob] chain $ \n1 ->
            withHydraNode bobSk [alice] chain $ \n2 -> do
              send n1 Init
              waitUntil [n1, n2] $ HeadIsOpen testHeadId (fromList [alice, bob])

              deadline <- newDeadlineFarEnoughFromNow
              depositId <- simulateDeposit chain testHeadId (utxoRef 500) deadline
              waitUntilMatch [n1, n2] $ \case
                CommitFinalized{depositTxId} | depositTxId == depositId -> Just ()
                _ -> Nothing

              headUTxO <- getHeadUTxO . headState <$> queryState n1
              fromMaybe mempty headUTxO `shouldBe` utxoRefs [500]

    -- Reproduces the version-race using a slow network.
    -- DecommitFinalized arrives at ALL nodes BEFORE the ReqSn
    -- echo. When the stale ReqSn(ver=0) echo arrives, both
    -- nodes already have version=1 → ReqSvNumberInvalid → snapshot stuck.
    it "snapshot does not get stuck on version race with slow network" $
      shouldRunInSim $
        withSimulatedChainAndSlowNetwork 25 0 $ \chain ->
          withHydraNode aliceSk [bob] chain $ \n1 ->
            withHydraNode bobSk [alice] chain $ \n2 -> do
              openHead2 n1 n2
              deadline <- newDeadlineFarEnoughFromNow
              depositId <- simulateDeposit chain testHeadId (utxoRef 500) deadline
              waitUntilMatch [n1, n2] $ \case
                CommitFinalized{depositTxId} | depositTxId == depositId -> Just ()
                _ -> Nothing
              -- Send a decommit and an L2 tx so there is pending work that
              -- triggers ReqSn(ver=0) immediately after the decommit snapshot
              -- confirms. With networkDelay=25s, DecommitFinalized arrives
              -- 5 seconds before the ReqSn echo — reproducing the race.
              send n1 (Decommit (SimpleTx 300 (utxoRef 500) (utxoRef 5000)))
              send n1 (NewTx (aValidTx 999))
              -- Wait for decommit snapshot to confirm
              waitUntilMatch [n1, n2] $ \case
                SnapshotConfirmed{snapshot = Snapshot{utxoToDecommit = Just _}} -> Just ()
                _ -> Nothing

              send n1 (NewTx (aValidTx 8888))
              -- The next snapshot must confirm with version=2 (deposit bumped
              -- 0→1, decommit bumps 1→2). Without the fix the head is
              -- permanently stuck: the stale ReqSn(ver=1) is rejected and
              -- the leader stays in RequestedSnapshot, blocking retries.
              waitUntilMatch [n1, n2] $ \case
                SnapshotConfirmed{snapshot = Snapshot{version = 2}} -> Just ()
                _ -> Nothing

    -- Reproduces the version-race for CommitFinalized using a slow network.
    -- After the deposit snapshot confirms (ver=0), maybeRequestNextSnapshot
    -- fires ReqSn(ver=0, sn=2) immediately for pending L2 txs. Then
    -- CommitFinalized bumps version to 1 before the echo returns (25s).
    -- The stale ReqSn(ver=0) is rejected with ReqSvNumberInvalid and nobody
    -- re-triggers ReqSn(ver=1) → head permanently stuck without the fix.
    it "snapshot does not get stuck on CommitFinalized version race with slow network" $
      shouldRunInSim $
        withSimulatedChainAndSlowNetwork 25 0 $ \chain ->
          -- Use a short depositPeriod (1s) so the deposit activates on the
          -- first chain tick (blockTime=20s), before tx 999 is snapshotted
          -- (ReqTx echo arrives at networkDelay=25s). This ensures tx 999 is
          -- still pending in localTxs when the deposit snapshot confirms.
          withHydraNode' (DepositPeriod 1) aliceSk [bob] chain $ \n1 ->
            withHydraNode' (DepositPeriod 1) bobSk [alice] chain $ \n2 -> do
              openHead2 n1 n2
              deadline <- newDeadlineFarEnoughFromNow
              -- Submit a deposit and a pending L2 tx so there is pending work
              -- when the deposit snapshot confirms (triggering immediate ReqSn).
              void $ simulateDeposit chain testHeadId (utxoRef 500) deadline
              send n1 (NewTx (aValidTx 999))
              -- Wait for the deposit snapshot to confirm (version still 0 at
              -- this point — CommitFinalized fires after posting to chain).
              waitUntilMatch [n1, n2] $ \case
                SnapshotConfirmed{snapshot = Snapshot{utxoToCommit = Just _}} -> Just ()
                _ -> Nothing
              -- After the deposit snapshot confirms, the leader sends
              -- ReqSn(ver=0, sn=2) for tx 999. CommitFinalized then arrives
              -- and bumps version to 1. The stale ReqSn(ver=0) echo is
              -- rejected. Without the fix the head gets permanently stuck
              -- as nobody re-triggers ReqSn(ver=1).
              waitUntilMatch [n1, n2] $ \case
                SnapshotConfirmed{snapshot = Snapshot{version = 1}} -> Just ()
                _ -> Nothing

    describe "in an open head" $ do
      it "sees the head closed by other nodes" $
        shouldRunInSim $ do
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2

                send n1 Close
                waitForNext n2
                  >>= assertHeadIsClosedWith 0

      it "valid new transactions are seen by all parties" $
        shouldRunInSim $ do
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2

                send n1 (NewTx (aValidTx 42))
                waitUntil [n1, n2] $ TxValid testHeadId 42

      it "valid new transactions get snapshotted" $
        shouldRunInSim $ do
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2

                let tx = aValidTx 42
                send n1 (NewTx tx)
                waitUntil [n1, n2] $ TxValid testHeadId 42

                let snapshot = testSnapshot 1 0 [tx] (utxoRefs [42])
                    sigs = aggregate [sign aliceSk snapshot, sign bobSk snapshot]
                waitUntil [n1] $ SnapshotConfirmed testHeadId snapshot sigs

                send n1 Close
                waitForNext n1 >>= assertHeadIsClosedWith 1

      it "confirms a snapshot although a follower lost its transaction" $
        shouldRunInSim $
          withSimulatedChainAndNetworkLosingFirst (\_ receiver msg -> receiver == bob && isReqTx msg) $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                send n1 (NewTx $ aValidTx 42)
                -- Only the leader's retransmission can deliver it to bob.
                waitUntil [n1, n2] $ TxValid testHeadId 42
                waitUntilMatch [n1, n2] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{confirmed}} -> guard $ confirmed == [aValidTx 42]
                  _ -> Nothing

      it "confirms a snapshot although the leader lost a follower's signature" $
        shouldRunInSim $
          withSimulatedChainAndNetworkLosingFirst (\sender receiver msg -> sender == bob && receiver == alice && isAckSn msg) $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                send n1 (NewTx $ aValidTx 42)
                -- Alice completes only from bob's answer to her retransmission.
                waitUntilMatch [n2, n1] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{confirmed}} -> guard $ confirmed == [aValidTx 42]
                  _ -> Nothing

      it "prunes an overflowing transaction and lets all three parties confirm a later merge" $
        shouldRunInSim $
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob, carol] chain $ \n1 ->
              withHydraNode bobSk [alice, carol] chain $ \n2 ->
                withHydraNode carolSk [alice, bob] chain $ \n3 -> do
                  let nodes = [n1, n2, n3]
                      limit = fromIntegral Accumulator.maxAccumulatorSize
                      initial = utxoRefs [1 .. limit]
                      split = SimpleTx 1 (utxoRef 1) (utxoRefs [limit + 1, limit + 2])
                      merge = SimpleTx 2 (utxoRefs [1, 2]) (utxoRef (limit + 3))
                  send n1 Init
                  waitUntil nodes $ HeadIsOpen testHeadId (fromList [alice, bob, carol])
                  depositHead chain nodes initial
                  send n3 (NewTx split)
                  waitUntilMatch nodes $ \case
                    SnapshotConfirmed{snapshot = Snapshot{confirmed, utxo}} -> guard $ null confirmed && utxo == initial
                    _ -> Nothing
                  send n2 (NewTx merge)
                  waitUntilMatch nodes $ \case
                    SnapshotConfirmed{snapshot = Snapshot{confirmed, utxo}} ->
                      guard $ confirmed == [merge] && utxo == applyTxTo merge initial
                    _ -> Nothing

      it "snapshots are created as long as transactions to snapshot exist" $
        shouldRunInSim $
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2

                -- Load the "ingest queue" of the head enough to have still
                -- pending transactions after a first snapshot request by
                -- alice. Note that we are in a deterministic simulation here.
                send n1 (NewTx $ aValidTx 40)
                send n1 (NewTx $ aValidTx 41)
                send n1 (NewTx $ aValidTx 42)

                -- Expect alice to create a snapshot from the first requested
                -- transaction right away which is the current snapshot policy.
                waitUntilMatch [n1, n2] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{number, confirmed}} ->
                    guard $ number == 1 && confirmed == [aValidTx 40]
                  _ -> Nothing

                -- Expect bob to also snapshot what did "not fit" into the first
                -- snapshot.
                waitUntilMatch [n1, n2] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{number, confirmed}} ->
                    -- NOTE: We sort the confirmed to be clear that the order may
                    -- be freely picked by the leader.
                    guard $ number == 2 && sort confirmed == [aValidTx 41, aValidTx 42]
                  _ -> Nothing

                -- As there are no pending transactions and snapshots anymore
                -- we expect to continue normally on seeing just another tx.
                send n1 (NewTx $ aValidTx 44)
                waitUntilMatch [n1, n2] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{number, confirmed}} ->
                    guard $ number == 3 && confirmed == [aValidTx 44]
                  _ -> Nothing

      it "depending transactions stay pending and are confirmed in order" $
        shouldRunInSim $
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 -> do
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                depositHead chain [n1, n2] $ utxoRefs [1, 2]

                let firstTx = SimpleTx 1 (utxoRef 1) (utxoRef 3)
                let secondTx = SimpleTx 2 (utxoRef 3) (utxoRef 4)
                -- Expect secondTx to be valid, but not applicable and stay pending
                send n2 (NewTx secondTx)
                -- The parent arrives after the ordinary retry budget runs out.
                threadDelay $ fromIntegral defaultTxTTL * waitDelay + 1
                send n1 (NewTx firstTx)

                waitUntil [n1, n2] $ TxValid testHeadId 1
                -- Local validation can happen before the first snapshot is signed.
                let snapshot1 = testSnapshot 2 1 [firstTx] (utxoRefs [2, 3])
                    sigs1 = aggregate [sign aliceSk snapshot1, sign bobSk snapshot1]
                    firstConfirmed = SnapshotConfirmed testHeadId snapshot1 sigs1
                    secondValid = TxValid testHeadId 2
                forM_ [n1, n2] $ \node -> do
                  observed <- waitUntilMatch [node] $ \out -> do
                    guard $ out == firstConfirmed || out == secondValid
                    pure out
                  waitUntil [node] $ if observed == firstConfirmed then secondValid else firstConfirmed

                waitUntil [n1, n2] $ do
                  let snapshot = testSnapshot 3 1 [secondTx] (utxoRefs [2, 4])
                      sigs = aggregate [sign aliceSk snapshot, sign bobSk snapshot]
                  SnapshotConfirmed testHeadId snapshot sigs

      it "confirms depending transactions when their parent arrives during the extra wait" $
        shouldRunInSim $
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                depositHead chain [n1, n2] $ utxoRefs [1, 2]
                let parent = SimpleTx 1 (utxoRef 1) (utxoRef 3)
                    child = SimpleTx 2 (utxoRef 3) (utxoRef 4)
                    grandchild = SimpleTx 3 (utxoRef 4) (utxoRef 5)
                send n2 (NewTx child)
                threadDelay 4.5
                send n2 (NewTx grandchild)
                threadDelay 1
                send n1 (NewTx parent)
                confirmedChain <- timeout 10 $ waitUntilMatch [n1, n2] $ \case
                  TxInvalid{} -> Just False
                  SnapshotConfirmed{snapshot = Snapshot{confirmed}} | grandchild `elem` confirmed -> Just True
                  _ -> Nothing
                shouldBe confirmedChain (Just True)

      it "depending transactions expire if not applicable in time" $
        shouldRunInSim $
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 -> do
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                depositHead chain [n1, n2] $ utxoRefs [1, 2]

                let firstTx = SimpleTx 1 (utxoRef 1) (utxoRef 3)
                let secondTx = SimpleTx 2 (utxoRef 3) (utxoRef 4)
                -- Expect secondTx to be valid, but not applicable and stay pending
                send n2 (NewTx secondTx)
                waitUntilMatch [n1, n2] $ \case
                  TxInvalid{transaction} -> guard $ transaction == secondTx
                  _ -> Nothing

                send n1 (NewTx firstTx)
                waitUntil [n1, n2] $ TxValid testHeadId 1

      it "sending two conflicting transactions should lead one being confirmed and one expired" $
        shouldRunInSim $
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 -> do
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                depositHead chain [n1, n2] $ utxoRefs [1, 2]

                let tx' =
                      SimpleTx
                        { txSimpleId = 1
                        , txInputs = utxoRef 1
                        , txOutputs = utxoRef 10
                        }
                    tx'' =
                      SimpleTx
                        { txSimpleId = 2
                        , txInputs = utxoRef 1
                        , txOutputs = utxoRef 11
                        }
                send n1 (NewTx tx')
                send n2 (NewTx tx'')
                waitUntil [n1, n2] $ do
                  let snapshot = testSnapshot 2 1 [tx'] (utxoRefs [2, 10])
                      sigs = aggregate [sign aliceSk snapshot, sign bobSk snapshot]
                  SnapshotConfirmed testHeadId snapshot sigs
                waitUntilMatch [n1, n2] $ \case
                  TxInvalid{transaction} -> guard $ transaction == tx''
                  _ -> Nothing

      -- A transaction that never becomes applicable is dropped as 'TxInvalid'
      -- once its TTL expires. The head has to stay usable afterwards: later
      -- transactions still confirm, and the head still closes and fans out the
      -- UTxO they produced. The ledger reason carried by 'TxInvalid' for a
      -- transaction missing its witness is pinned in
      -- 'Hydra.Ledger.CardanoSpec'; 'SimpleTx' has no notion of witnesses.
      it "stays usable after a transaction was dropped as invalid" $
        shouldRunInSim $
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                depositHead chain [n1, n2] $ utxoRefs [1, 2]

                -- Spends an output the head never holds, so it cannot ever apply.
                let neverApplicable = SimpleTx 1 (utxoRef 99) (utxoRef 100)
                send n1 (NewTx neverApplicable)
                waitUntilMatch [n1, n2] $ \case
                  TxInvalid{transaction} -> guard $ transaction == neverApplicable
                  _ -> Nothing

                let nextTx = SimpleTx 2 (utxoRef 1) (utxoRef 3)
                send n1 (NewTx nextTx)
                waitUntil [n1, n2] $ TxValid testHeadId 2
                waitUntilMatch [n1, n2] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{confirmed}} -> guard $ nextTx `elem` confirmed
                  _ -> Nothing

                send n1 Close
                waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                send n1 Fanout
                waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [2, 3]}

      it "outputs utxo from confirmed snapshot when client requests it" $
        shouldRunInSim $ do
          withSimulatedChainAndNetwork $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                depositHead chain [n1, n2] $ utxoRefs [1, 2]

                let newTx = (aValidTx 42){txInputs = utxoRefs [1]}
                send n1 (NewTx newTx)

                let snapshot = testSnapshot 2 1 [newTx] (utxoRefs [2, 42])
                    sigs = aggregate [sign aliceSk snapshot, sign bobSk snapshot]

                waitUntil [n1, n2] $ SnapshotConfirmed testHeadId snapshot sigs

                headUTxO <- getHeadUTxO . headState <$> queryState n1
                fromMaybe mempty headUTxO `shouldBe` utxoRefs [2, 42]

      describe "Incremental commit" $ do
        it "deposits with empty utxo are ignored" $
          shouldRunInSim $
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [] chain $ \n1 -> do
                openHead n1
                deadline <- newDeadlineFarEnoughFromNow
                txid <- simulateDeposit chain testHeadId mempty deadline
                -- NOTE: Deposit is not picked up and eventually expires
                asExpected <- waitUntilMatch [n1] $ \case
                  DepositExpired{depositTxId} -> True <$ guard (depositTxId == txid)
                  CommitApproved{} -> Just False
                  _ -> Nothing
                shouldBe asExpected True

        prop "deposits with deadline in the past are ignored" $ \seconds ->
          ioProperty $
            shouldRunInSim $
              withSimulatedChainAndNetwork $ \chain ->
                withHydraNode aliceSk [] chain $ \n1 -> do
                  openHead n1
                  deadlineInThePast <- addUTCTime (getNegative seconds) <$> getCurrentTime
                  txid <- simulateDeposit chain testHeadId (utxoRef 123) deadlineInThePast
                  asExpected <- waitUntilMatch [n1] $ \case
                    DepositExpired{depositTxId} -> True <$ guard (depositTxId == txid)
                    CommitApproved{} -> Just False
                    _ -> Nothing
                  pure $
                    asExpected
                      & counterexample "Deposit with deadline in the past approved instead of expired"

        it "deposits with deadline too soon are ignored" $ do
          let depositPeriod = DP.toNominalDiffTime defaultDepositPeriod
          -- NOTE: Any deadline between now and deposit period should
          -- eventually result in an expired deposit.
          forAll (chooseEnum (0, depositPeriod)) $ \deadlineDiff ->
            ioProperty $
              shouldRunInSim $
                withSimulatedChainAndNetwork $ \chain ->
                  withHydraNode aliceSk [] chain $ \n1 -> do
                    openHead n1
                    deadlineTooEarly <- addUTCTime deadlineDiff <$> getCurrentTime
                    txid <- simulateDeposit chain testHeadId (utxoRef 123) deadlineTooEarly
                    asExpected <- waitUntilMatch [n1] $ \case
                      DepositExpired{depositTxId} -> True <$ guard (depositTxId == txid)
                      CommitApproved{} -> Just False
                      _ -> Nothing
                    pure $
                      asExpected
                        & counterexample "Deposit with deadline too soon approved instead of expired"
                        & counterexample ("Deadline: " <> show deadlineTooEarly)

        it "commit snapshot only approved when deadline not too soon" $ do
          shouldRunInSim $
            withSimulatedChainAndNetwork $ \chain -> do
              -- NOTE: All nodes in a head share the same deposit period.
              let dp = defaultDepositPeriod
              withHydraNode' dp aliceSk [bob] chain $ \n1 ->
                withHydraNode' dp bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  -- NOTE: The deadline is too soon relative to the deposit period.
                  deadline <- addUTCTime 600 <$> getCurrentTime
                  txid <- simulateDeposit chain testHeadId (utxoRef 123) deadline
                  waitUntilMatch [n1, n2] $ \case
                    CommitRecorded{utxoToCommit} ->
                      guard (123 `member` utxoToCommit)
                    _ -> Nothing
                  waitUntilMatch [n1, n2] $ \case
                    DepositExpired{depositTxId} -> guard $ depositTxId == txid
                    _ -> Nothing

        it "deposits are only processed after settled" $ do
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [] chain $ \n1 -> do
                openHead n1
                deadline <- newDeadlineFarEnoughFromNow
                depositTxId <- simulateDeposit chain testHeadId (utxoRef 123) deadline
                waitUntilMatch [n1] $ \case
                  CommitRecorded{pendingDeposit} -> guard (pendingDeposit == depositTxId)
                  _ -> Nothing
                -- No approval yet, as the deposit is not settled
                let waitForApproval = waitUntilMatch [n1] $ \case
                      CommitApproved{utxoToCommit} -> guard (utxoToCommit == utxoRef 123)
                      _ -> Nothing
                timeout (realToFrac $ DP.toNominalDiffTime defaultDepositPeriod) waitForApproval >>= \case
                  Nothing -> pure ()
                  Just _ -> failure "Deposit was approved before deadline expired"
                -- Now it should get approved
                waitForApproval

        it "commit snapshot only approved when deposit settled" $
          shouldRunInSim $
            withSimulatedChainAndNetwork $ \chain -> do
              -- NOTE: All nodes in a head share the same deposit period.
              let dp = defaultDepositPeriod
              withHydraNode' dp aliceSk [bob] chain $ \n1 ->
                withHydraNode' dp bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  deadline <- newDeadlineFarEnoughFromNow
                  txid <- simulateDeposit chain testHeadId (utxoRef 123) deadline
                  waitUntilMatch [n1, n2] $ \case
                    CommitRecorded{pendingDeposit} -> guard (pendingDeposit == txid)
                    _ -> Nothing
                  -- No approval yet, as the deposit is not settled
                  let waitForApproval = waitUntilMatch [n1, n2] $ \case
                        CommitApproved{utxoToCommit} -> guard (utxoToCommit == utxoRef 123)
                        _ -> Nothing
                  timeout (realToFrac $ DP.toNominalDiffTime dp) waitForApproval >>= \case
                    Nothing -> pure ()
                    Just _ -> failure "Deposit was approved before the deposit period passed"
                  -- Now it should get approved
                  waitForApproval

        it "requested commits get approved" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let depositUTxO = utxoRefs [11]
                  deadline <- newDeadlineFarEnoughFromNow
                  depositTxId <- simulateDeposit chain testHeadId depositUTxO deadline
                  waitUntil [n1, n2] $ CommitRecorded{headId = testHeadId, utxoToCommit = depositUTxO, pendingDeposit = depositTxId, deadline}

                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{utxoToCommit}} ->
                      utxoToCommit >>= guard . (11 `member`)
                    _ -> Nothing

                  waitUntil [n1] $ CommitApproved{headId = testHeadId, utxoToCommit = depositUTxO}
                  waitUntil [n1] $ CommitFinalized{headId = testHeadId, depositTxId}

                  headUTxO <- getHeadUTxO . headState <$> queryState n1
                  fromMaybe mempty headUTxO `shouldSatisfy` member 11

        it "adopts a deposit snapshot settled on-chain even if a peer withholds its AckSn" $
          shouldRunInSim $
            withSimulatedChainAndNetworkWithholdingAckSn bob $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let depositUTxO = utxoRefs [11]
                  -- Bob completes the multisignature locally and posts the
                  -- increment; both nodes observe it and bump to version 1.
                  depositHead chain [n1, n2] depositUTxO
                  -- Alice never receives Bob's AckSn, but the increment carries
                  -- the full multisignature on-chain: she adopts snapshot 1
                  -- from the observation.
                  waitUntilMatch [n1] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number, utxoToCommit}} ->
                      guard (number == 1 && utxoToCommit == Just depositUTxO)
                    _ -> Nothing
                  -- Having adopted it, Alice is no longer blocked behind an
                  -- in-flight snapshot and acks Bob's next ReqSn. Bob still
                  -- withholds his AckSns, so Alice cannot confirm snapshot 2
                  -- herself. Bob can, and only with Alice's signature, which
                  -- proves she has moved on.
                  send n1 (NewTx (aValidTx 42))
                  waitUntilMatch [n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number, confirmed}} ->
                      guard (number == 2 && 42 `elem` (txId <$> confirmed))
                    _ -> Nothing

        it "can close and fanout with a deposit snapshot adopted from the chain" $
          shouldRunInSim $
            withSimulatedChainAndNetworkWithholdingAckSn bob $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let depositUTxO = utxoRefs [11]
                  depositHead chain [n1, n2] depositUTxO
                  waitUntilMatch [n1] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number, utxoToCommit}} ->
                      guard (number == 1 && utxoToCommit == Just depositUTxO)
                    _ -> Nothing
                  -- Alice closes with the adopted snapshot, so the deposit is
                  -- not lost to the withheld AckSn.
                  send n1 Close
                  waitUntilMatch [n1, n2] $ \case
                    HeadIsClosed{snapshotNumber} -> guard $ snapshotNumber == 1
                    _ -> Nothing
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n1 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = depositUTxO}

        it "contests a stale close with a deposit snapshot adopted from the chain" $
          shouldRunInSim $
            -- Bob acks snapshot 1 like an honest party and withholds from
            -- snapshot 2 on.
            withSimulatedChainAndNetworkWithholdingAckSnFrom bob 2 $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  -- Snapshot 1 confirms for both, with nothing pending.
                  send n1 (NewTx (aValidTx 42))
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number}} -> guard (number == 1)
                    _ -> Nothing
                  -- Snapshot 2 carries the deposit. Only Bob confirms it and
                  -- posts the increment; Alice adopts it from the observation.
                  let depositUTxO = utxoRefs [11]
                  depositHead chain [n1, n2] depositUTxO
                  waitUntilMatch [n1] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number, utxoToCommit}} ->
                      guard (number == 2 && utxoToCommit == Just depositUTxO)
                    _ -> Nothing
                  -- Bob closes with snapshot 1, signed at version 0, against
                  -- the head at version 1: a 'CloseUsed' the validator accepts
                  -- but the head could not be fanned out from. His node
                  -- refuses to build such a close, so it is injected as
                  -- observed.
                  deadline <- addUTCTime (CP.toNominalDiffTime defaultContestationPeriod) <$> getCurrentTime
                  injectChainEvent n1 Observation{observedTx = OnCloseTx testHeadId 1 deadline mempty, newChainState = SimpleChainState{slot = ChainSlot 0}}
                  injectChainEvent n2 Observation{observedTx = OnCloseTx testHeadId 1 deadline mempty, newChainState = SimpleChainState{slot = ChainSlot 0}}
                  waitUntilMatch [n1, n2] $ \case
                    HeadIsClosed{snapshotNumber} -> guard $ snapshotNumber == 1
                    _ -> Nothing
                  -- Alice holds the adopted multisignature and contests with it.
                  waitUntilMatch [n1, n2] $ \case
                    HeadIsContested{snapshotNumber} -> guard $ snapshotNumber == 2
                    _ -> Nothing
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n1 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [11, 42]}

        it "can process multiple commits" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let depositUTxO = utxoRefs [11]
                  let depositUTxO2 = utxoRefs [22]
                  deadline <- newDeadlineFarEnoughFromNow
                  deposit1 <- simulateDeposit chain testHeadId depositUTxO deadline
                  deposit2 <- simulateDeposit chain testHeadId depositUTxO2 deadline
                  waitUntil [n1] $ CommitRecorded{headId = testHeadId, utxoToCommit = depositUTxO, pendingDeposit = deposit1, deadline}
                  waitUntil [n2] $ CommitRecorded{headId = testHeadId, utxoToCommit = depositUTxO2, pendingDeposit = deposit2, deadline}
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{utxoToCommit}} ->
                      utxoToCommit >>= guard . (11 `member`)
                    _ -> Nothing

                  waitUntil [n1] $ CommitApproved{headId = testHeadId, utxoToCommit = depositUTxO}
                  waitUntil [n1] $ CommitFinalized{headId = testHeadId, depositTxId = deposit1}
                  send n2 (NewTx $ aValidTx 3)
                  waitUntil [n1, n2] $ TxValid testHeadId 3
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{utxoToCommit}} ->
                      utxoToCommit >>= guard . (22 `member`)
                    _ -> Nothing
                  waitUntil [n2] $ CommitApproved{headId = testHeadId, utxoToCommit = depositUTxO2}
                  waitUntil [n2] $ CommitFinalized{headId = testHeadId, depositTxId = deposit2}
                  send n1 Close
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n2 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [3, 11, 22]}

        it "can process transactions while commit pending" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let depositUTxO = utxoRefs [11]
                  deadline <- newDeadlineFarEnoughFromNow
                  depositTxId <- simulateDeposit chain testHeadId depositUTxO deadline
                  waitUntilMatch [n1, n2] $ \case
                    CommitRecorded{utxoToCommit} ->
                      guard (11 `member` utxoToCommit)
                    _ -> Nothing
                  let normalTx = aValidTx 3
                  send n2 (NewTx normalTx)
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{confirmed}} -> guard $ normalTx `elem` confirmed
                    _ -> Nothing
                  waitUntil [n1, n2] $ CommitFinalized{headId = testHeadId, depositTxId}
                  send n1 Close
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n2 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [3, 11]}

        -- XXX: This could be a single node test
        it "can close with commit in flight" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 -> do
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let depositUTxO = utxoRefs [11]
                  deadline <- newDeadlineFarEnoughFromNow
                  depositTxId <- simulateDeposit chain testHeadId depositUTxO deadline
                  waitUntil [n1] $ CommitRecorded{headId = testHeadId, utxoToCommit = depositUTxO, pendingDeposit = depositTxId, deadline}
                  waitUntilMatch [n1] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{utxoToCommit}} ->
                      utxoToCommit >>= guard . (11 `member`)
                    _ -> Nothing

                  send n1 Close
                  waitUntilMatch [n1, n2] $ \case
                    HeadIsClosed{snapshotNumber} -> guard $ snapshotNumber == 1
                    _ -> Nothing
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n2 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [11]}

        -- XXX: This could be a single node test
        it "fanout utxo is correct after a commit" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 -> do
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let depositUTxO = utxoRefs [11]
                  deadline <- newDeadlineFarEnoughFromNow
                  depositTxId <- simulateDeposit chain testHeadId depositUTxO deadline
                  waitUntil [n2] $ CommitRecorded{headId = testHeadId, utxoToCommit = depositUTxO, pendingDeposit = depositTxId, deadline}
                  waitUntil [n1] $ CommitFinalized{headId = testHeadId, depositTxId}
                  send n1 Close
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n2 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = depositUTxO}

        -- XXX: This could be a single node test
        it "multiple commits and decommits in sequence" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 -> do
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  depositHead chain [n1, n2] $ utxoRefs [11, 22]

                  let decommitTx = SimpleTx 1 (utxoRef 11) (utxoRef 42)
                  send n2 (Decommit decommitTx)
                  waitUntil [n1, n2] $
                    DecommitRequested{headId = testHeadId, decommitTx, utxoToDecommit = utxoRefs [42]}

                  waitUntilMatch [n1] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{utxoToDecommit}} ->
                      utxoToDecommit >>= guard . (42 `member`)
                    _ -> Nothing

                  waitUntil [n1, n2] $ DecommitApproved{headId = testHeadId, decommitTxId = txId decommitTx, utxoToDecommit = utxoRef 42}
                  waitUntil [n1, n2] $ DecommitFinalized{headId = testHeadId, distributedUTxO = utxoRef 42}
                  send n1 Close
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n2 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [22]}

        it "commit and decommit same utxo" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 -> do
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let depositUTxO = utxoRefs [11]
                  deadline <- newDeadlineFarEnoughFromNow
                  depositTxId <- simulateDeposit chain testHeadId depositUTxO deadline
                  waitUntil [n1] $ CommitRecorded{headId = testHeadId, utxoToCommit = depositUTxO, pendingDeposit = depositTxId, deadline}
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{utxoToCommit}} ->
                      utxoToCommit >>= guard . (11 `member`)
                    _ -> Nothing
                  waitUntil [n1] $ CommitFinalized{headId = testHeadId, depositTxId}

                  headUTxO <- getHeadUTxO . headState <$> queryState n1
                  fromMaybe mempty headUTxO `shouldBe` utxoRefs [11]

                  let decommitTx = SimpleTx 1 (utxoRef 11) (utxoRef 88)
                  send n2 (Decommit decommitTx)
                  waitUntil [n1, n2] $
                    DecommitRequested{headId = testHeadId, decommitTx, utxoToDecommit = utxoRefs [88]}
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{utxoToDecommit}} ->
                      utxoToDecommit >>= guard . (88 `member`)
                    _ -> Nothing

                  waitUntil [n1, n2] $ DecommitApproved{headId = testHeadId, decommitTxId = txId decommitTx, utxoToDecommit = utxoRefs [88]}
                  waitUntil [n1, n2] $ DecommitFinalized{headId = testHeadId, distributedUTxO = utxoRef 88}

                  headUTxO2 <- getHeadUTxO . headState <$> queryState n1
                  fromMaybe mempty headUTxO2 `shouldSatisfy` (not . member 11)

      describe "Decommit" $ do
        it "can request decommit" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2

                  let decommitTx = aValidTx 42
                  send n1 (Decommit decommitTx)
                  waitUntil [n1, n2] $
                    DecommitRequested{headId = testHeadId, decommitTx, utxoToDecommit = utxoRefs [42]}

        it "requested decommits get approved" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let decommitTx = aValidTx 42
                  send n2 (Decommit decommitTx)
                  waitUntil [n1, n2] $
                    DecommitRequested{headId = testHeadId, decommitTx, utxoToDecommit = utxoRefs [42]}

                  waitUntilMatch [n1] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{utxoToDecommit}} ->
                      utxoToDecommit >>= guard . (42 `member`)
                    _ -> Nothing

                  waitUntil [n1, n2] $ DecommitApproved{headId = testHeadId, decommitTxId = txId decommitTx, utxoToDecommit = utxoRefs [42]}
                  waitUntil [n1, n2] $ DecommitFinalized{headId = testHeadId, distributedUTxO = utxoRef 42}

                  headUTxO <- getHeadUTxO . headState <$> queryState n1
                  fromMaybe mempty headUTxO `shouldSatisfy` (not . member 42)

        it "adopts a decommit snapshot settled on-chain even if a peer withholds its AckSn" $
          shouldRunInSim $
            withSimulatedChainAndNetworkWithholdingAckSn bob $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let decommitTx = aValidTx 42
                  send n2 (Decommit decommitTx)
                  waitUntil [n1, n2] $
                    DecommitRequested{headId = testHeadId, decommitTx, utxoToDecommit = utxoRefs [42]}
                  -- Bob completes the multisignature locally and posts the
                  -- decrement; Alice never receives his AckSn but adopts the
                  -- snapshot from the multisignature carried on-chain.
                  waitUntil [n1, n2] $ DecommitFinalized{headId = testHeadId, distributedUTxO = utxoRef 42}
                  waitUntilMatch [n1] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number, utxoToDecommit}} ->
                      guard (number == 1 && utxoToDecommit == Just (utxoRefs [42]))
                    _ -> Nothing
                  -- Alice is not stuck behind the in-flight snapshot and acks
                  -- the next one, which only Bob can confirm.
                  send n1 (NewTx (aValidTx 43))
                  waitUntilMatch [n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number, confirmed}} ->
                      guard (number == 2 && 43 `elem` (txId <$> confirmed))
                    _ -> Nothing

        it "can only process one decommit at once" $
          shouldRunInSim $
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let decommitTx1 = aValidTx 42
                  send n1 (Decommit{decommitTx = decommitTx1})
                  waitUntil [n1, n2] $
                    DecommitRequested{headId = testHeadId, decommitTx = decommitTx1, utxoToDecommit = utxoRefs [42]}

                  let decommitTx2 = aValidTx 22
                  send n2 (Decommit{decommitTx = decommitTx2})
                  waitUntil [n2] $
                    DecommitInvalid
                      { headId = testHeadId
                      , decommitTx = decommitTx2
                      , decommitInvalidReason = DecommitAlreadyInFlight{otherDecommitTxId = txId decommitTx1}
                      }

                  waitUntil [n1, n2] $ DecommitFinalized{headId = testHeadId, distributedUTxO = utxoRef 42}

                  send n2 (Decommit{decommitTx = decommitTx2})
                  waitUntil [n1, n2] $ DecommitApproved{headId = testHeadId, decommitTxId = txId decommitTx2, utxoToDecommit = utxoRefs [22]}
                  waitUntil [n1, n2] $ DecommitFinalized{headId = testHeadId, distributedUTxO = utxoRef 22}

        it "can process transactions while decommit pending" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2

                  let decommitTx = aValidTx 42
                  send n2 (Decommit{decommitTx})
                  waitUntil [n1, n2] $
                    DecommitRequested{headId = testHeadId, decommitTx, utxoToDecommit = utxoRefs [42]}
                  waitUntil [n1, n2] $
                    DecommitApproved{headId = testHeadId, decommitTxId = 42, utxoToDecommit = utxoRefs [42]}

                  let normalTx = aValidTx 3
                  send n2 (NewTx normalTx)
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{confirmed}} -> guard $ normalTx `elem` confirmed
                    _ -> Nothing

                  waitUntil [n1, n2] $ DecommitFinalized{headId = testHeadId, distributedUTxO = utxoRef 42}

        it "can fanout with decommit in flight" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 -> do
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let decommitTx = aValidTx 42
                  send n2 (Decommit{decommitTx})
                  -- Close while the decommit is still in flight
                  send n1 Close
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n1 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [42]}

        it "can fanout after a decommit" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 -> do
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let decommitTx = aValidTx 42
                  send n2 (Decommit{decommitTx})
                  waitUntil [n1, n2] $
                    DecommitApproved
                      { headId = testHeadId
                      , decommitTxId = txId decommitTx
                      , utxoToDecommit = utxoRefs [42]
                      }
                  send n1 Close
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n1 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = mempty}

        it "can fanout with empty utxo" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 -> do
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  let decommitTx = aValidTx 42
                  send n2 (Decommit{decommitTx})
                  waitUntil [n1, n2] $
                    DecommitApproved
                      { headId = testHeadId
                      , decommitTxId = txId decommitTx
                      , utxoToDecommit = utxoRefs [42]
                      }
                  waitUntil [n1, n2] $
                    DecommitFinalized
                      { headId = testHeadId
                      , distributedUTxO = utxoRef 42
                      }
                  let decommitTx2 = aValidTx 88
                  send n1 (Decommit{decommitTx = decommitTx2})
                  waitUntil [n1, n2] $
                    DecommitFinalized
                      { headId = testHeadId
                      , distributedUTxO = utxoRef 88
                      }
                  send n1 Close
                  waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                  send n1 Fanout
                  waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs []}

      describe "Side load snapshot" $ do
        it "head remains functional after side-loading a snapshot" $
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  -- Produce confirmed snapshot sn=1 with tx 42 included.
                  let tx = aValidTx 42
                  send n1 (NewTx tx)
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number}} -> guard $ number == 1
                    _ -> Nothing
                  -- Capture sn=1 and immediately side-load it on all nodes,
                  -- resetting local state back to the confirmed snapshot.
                  snapshot1 <- getConfirmedSnapshotFromNode n1
                  send n1 (SideLoadSnapshot snapshot1)
                  send n2 (SideLoadSnapshot snapshot1)
                  waitUntil [n1, n2] $ SnapshotSideLoaded{headId = testHeadId, snapshotNumber = 1}
                  -- After sideload the head must still be functional: a new
                  -- transaction can be submitted and confirmed by all parties.
                  let tx2 = aValidTx 88
                  send n1 (NewTx tx2)
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number}} -> guard $ number == 2
                    _ -> Nothing

        it "side-loaded deposit snapshot allows spending the deposited UTxO" $
          -- NOTE: This is a regression test: after a deposit is confirmed and
          -- its on-chain increment finalized, side-loading the deposit snapshot
          -- must restore localUTxO to include the deposited funds. The deposit
          -- snapshot has utxo=⦰ and utxoToCommit={11}, so naive sideload using
          -- only snapshot.utxo leaves localUTxO=⦰, making any tx spending the
          -- deposited input invalid.
          shouldRunInSim $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [bob] chain $ \n1 ->
                withHydraNode bobSk [alice] chain $ \n2 -> do
                  openHead2 n1 n2
                  -- Deposit utxoRef 11 and wait for the on-chain increment to
                  -- finalize. Confirmed snapshot is now sn=1, sv=0,
                  -- utxo={}, utxoToCommit={11}, and version=1 on-chain.
                  depositHead chain [n1, n2] $ utxoRefs [11]
                  -- Capture the deposit snapshot (sn=1) before submitting any
                  -- further transactions.
                  depositSnapshot <- getConfirmedSnapshotFromNode n1
                  -- Side-load the deposit snapshot on all nodes, resetting
                  -- confirmed snapshot and local state.
                  send n1 (SideLoadSnapshot depositSnapshot)
                  send n2 (SideLoadSnapshot depositSnapshot)
                  waitUntil [n1, n2] $ SnapshotSideLoaded{headId = testHeadId, snapshotNumber = 1}
                  -- A tx spending from the deposited utxoRef 11 must be valid
                  -- after sideload. Without the fix, localUTxO would be ⦰ and
                  -- this would be TxInvalid with BadInputsUTxO.
                  let spendDeposit = SimpleTx{txSimpleId = 42, txInputs = utxoRefs [11], txOutputs = utxoRefs [42]}
                  send n1 (NewTx spendDeposit)
                  waitUntil [n1, n2] $ TxValid testHeadId 42
                  -- Both nodes should reach a new confirmed snapshot.
                  waitUntilMatch [n1, n2] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number}} -> guard $ number == 2
                    _ -> Nothing

    it "can be finalized by all parties after contestation period" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [bob] chain $ \n1 ->
            withHydraNode bobSk [alice] chain $ \n2 -> do
              openHead2 n1 n2
              send n1 Close
              forM_ [n1, n2] $ waitForNext >=> assertHeadIsClosed
              waitUntil [n1, n2] $ ReadyToFanout testHeadId
              send n1 Fanout
              send n2 Fanout
              waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = mempty}

    it "selective partial fanout keeps the head open; other parties do not steamroll the remainder" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [bob] chain $ \n1 ->
            withHydraNode bobSk [alice] chain $ \n2 -> do
              openHead2 n1 n2
              -- Create UTxO [1, 2] in the head so the partial fanout test is meaningful.
              -- aValidTx has empty inputs, so it's valid even against empty initial UTxO.
              send n1 (NewTx (aValidTx 1))
              send n1 (NewTx (aValidTx 2))
              waitUntilMatch [n1, n2] $ \case
                SnapshotConfirmed{snapshot = Snapshot{utxo}} -> guard $ utxo == utxoRefs [1, 2]
                _ -> Nothing
              send n1 Close
              forM_ [n1, n2] $ waitForNext >=> assertHeadIsClosed
              waitUntil [n1, n2] $ ReadyToFanout testHeadId
              -- n1 selectively fans out only UTxO 1. The head must stay open with
              -- UTxO 2 remaining; crucially n2 (which did not initiate) must NOT
              -- auto-drain the remainder.
              send n1 (PartialFanout (utxoRef 1))
              waitUntilMatch [n1, n2] $ \case
                HeadPartiallyFannedOut{remainingUTxO} -> guard $ remainingUTxO == utxoRefs [2]
                _ -> Nothing
              -- n1 then fans out the rest, which finalizes the head with all UTxO.
              send n1 (PartialFanout (utxoRef 2))
              waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [1, 2]}

    it "selective partial fanout can be continued by a different party" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [bob] chain $ \n1 ->
            withHydraNode bobSk [alice] chain $ \n2 -> do
              openHead2 n1 n2
              send n1 (NewTx (aValidTx 1))
              send n1 (NewTx (aValidTx 2))
              waitUntilMatch [n1, n2] $ \case
                SnapshotConfirmed{snapshot = Snapshot{utxo}} -> guard $ utxo == utxoRefs [1, 2]
                _ -> Nothing
              send n1 Close
              forM_ [n1, n2] $ waitForNext >=> assertHeadIsClosed
              waitUntil [n1, n2] $ ReadyToFanout testHeadId
              -- n1 starts the selective fanout (distributing UTxO 1)...
              send n1 (PartialFanout (utxoRef 1))
              waitUntilMatch [n1, n2] $ \case
                HeadPartiallyFannedOut{remainingUTxO} -> guard $ remainingUTxO == utxoRefs [2]
                _ -> Nothing
              -- ...but n2 (a different party) drives the next step. Any party in
              -- FanoutProgress may continue the fanout; observers only wait.
              send n2 (PartialFanout (utxoRef 2))
              waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [1, 2]}

    it "contest automatically when detecting closing with old snapshot" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [bob] chain $ \n1 ->
            withHydraNode bobSk [alice] chain $ \n2 -> do
              openHead2 n1 n2

              -- Perform a transaction to produce the latest snapshot, number 1
              let tx = aValidTx 42
              send n2 (NewTx tx)
              waitUntilMatch [n1, n2] $ \case
                SnapshotConfirmed{snapshot = Snapshot{number}} -> guard $ number == 1
                _ -> Nothing

              -- Have n1 & n2 observe a close with not the latest snapshot
              let deadline = arbitrary `generateWith` 42
              -- XXX: This is a bit cumbersome and maybe even incorrect (chain
              -- states), the simulated chain should provide a way to inject an
              -- 'OnChainTx' without providing a chain state?
              injectChainEvent n1 Observation{observedTx = OnCloseTx testHeadId 0 deadline mempty, newChainState = SimpleChainState{slot = ChainSlot 0}}
              injectChainEvent n2 Observation{observedTx = OnCloseTx testHeadId 0 deadline mempty, newChainState = SimpleChainState{slot = ChainSlot 0}}

              waitUntilMatch [n1, n2] $ \case
                HeadIsClosed{snapshotNumber} -> guard $ snapshotNumber == 0
                _ -> Nothing

              -- Expect n1 to contest with latest snapshot, number 1
              waitUntilMatch [n1, n2] $ \case
                HeadIsContested{snapshotNumber} -> guard $ snapshotNumber == 1
                _ -> Nothing

    describe "with a peer withholding its AckSn" $ do
      it "fans out a head closed with the snapshot only the peer confirmed" $
        shouldRunInSim $
          withSimulatedChainAndNetworkWithholdingAckSn bob $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                send n1 (NewTx (aValidTx 42))
                -- Only Bob sees snapshot 1 confirmed; Alice lacks his AckSn.
                waitUntilMatch [n2] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{number}} -> guard (number == 1)
                  _ -> Nothing
                send n2 Close
                waitUntilMatch [n1, n2] $ \case
                  HeadIsClosed{snapshotNumber} -> guard (snapshotNumber == 1)
                  _ -> Nothing
                waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                -- Alice adopted snapshot 1 from the close and fans out with it.
                send n1 Fanout
                waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [42]}

      it "fans out a head contested with the snapshot only the peer confirmed" $
        shouldRunInSim $
          withSimulatedChainAndNetworkWithholdingAckSn bob $ \chain ->
            withHydraNode aliceSk [bob] chain $ \n1 ->
              withHydraNode bobSk [alice] chain $ \n2 -> do
                openHead2 n1 n2
                send n1 (NewTx (aValidTx 42))
                waitUntilMatch [n2] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{number}} -> guard (number == 1)
                  _ -> Nothing
                -- A close with the initial snapshot, which Alice has no newer
                -- confirmed snapshot to contest. The deadline must lie ahead,
                -- so the head is not ready to fan out before the contest.
                deadline <- addUTCTime (CP.toNominalDiffTime defaultContestationPeriod) <$> getCurrentTime
                injectChainEvent n1 Observation{observedTx = OnCloseTx testHeadId 0 deadline mempty, newChainState = SimpleChainState{slot = ChainSlot 0}}
                injectChainEvent n2 Observation{observedTx = OnCloseTx testHeadId 0 deadline mempty, newChainState = SimpleChainState{slot = ChainSlot 0}}
                -- Bob contests with snapshot 1, and Alice adopts it from the
                -- contest.
                waitUntilMatch [n1, n2] $ \case
                  HeadIsContested{snapshotNumber} -> guard (snapshotNumber == 1)
                  _ -> Nothing
                waitUntil [n1, n2] $ ReadyToFanout{headId = testHeadId}
                send n1 Fanout
                waitUntil [n1, n2] $ HeadIsFinalized{headId = testHeadId, finalizedUTxO = utxoRefs [42]}

  describe "Hydra Node Logging" $ do
    it "traces processing of events" $ do
      let result = runSimTrace $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [] chain $ \n1 -> do
                send n1 Init
                waitUntil [n1] $ HeadIsOpen testHeadId (fromList [alice])

          logs = selectTraceEventsDynamic @_ @(HydraNodeLog SimpleTx) result

      logs
        `shouldContain` [BeginInput alice 1 (ClientInput Init)]
      logs
        `shouldContain` [EndInput alice 1]

    it "traces handling of effects" $ do
      let result = runSimTrace $ do
            withSimulatedChainAndNetwork $ \chain ->
              withHydraNode aliceSk [] chain $ \n1 -> do
                send n1 Close
                msg <- waitForNextMessage n1
                msg `shouldSatisfy` \case
                  CommandFailed{} -> True
                  _ -> False

          logs = selectTraceEventsDynamic @_ @(HydraNodeLog SimpleTx) result

      logs
        `shouldSatisfy` any
          ( \case
              (BeginEffect _ _ _ (ClientEffect CommandFailed{})) -> True
              _ -> False
          )
      logs `shouldContain` [EndEffect alice 1 0]

  describe "rolling back & forward does not make the node crash" $ do
    it "does work for rollbacks past init" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [] chain $ \n1 -> do
            send n1 Init
            waitUntil [n1] $ HeadIsOpen testHeadId (fromList [alice])
            -- We expect the Init to be rolled back and forward again
            rollbackAndForward chain 1
            -- We expect the node to be open again and let us close
            send n1 Close
            waitUntilMatch [n1] $ guard . headIsClosed testHeadId

    it "does work for rollbacks past open" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain ->
          withHydraNode aliceSk [] chain $ \n1 -> do
            send n1 Init
            waitUntil [n1] $ HeadIsOpen testHeadId (fromList [alice])
            -- We expect the Init (which now opens the head directly) to be
            -- rolled back and forward again
            rollbackAndForward chain 1
            -- We expect the node to still work and let us post L2 transactions
            send n1 (NewTx (aValidTx 42))
            waitUntil [n1] $ TxValid testHeadId 42

  -- Regression test reproducing the demo bug: alice goes offline, alice-mirror
  -- signs on her behalf (snapshot 2 confirms), then alice-mirror also goes
  -- offline. Alice restarts with only her stale state (snapshot 1) and cannot
  -- sign the pending ReqSn(3) because seenSn=1 ≠ sn-1=2.
  --
  -- Leader rotation with bob sending Init (parties = [bob, alice, carol]):
  --   sn=1 → bob, sn=2 → alice (alice-mirror acts as alice), sn=3 → carol
  --
  -- Note that this is effectively a Known Problem, that we're going to
  -- consider solvable by using the snapshot sideload functionality; i.e. just
  -- bring alice and alice-mirror to the correct snapshot manually.
  describe "node restart and snapshot recovery" $ do
    xit "emits SnapshotConfirmed to bob when alice reconnects and signs the pending snapshot" $
      shouldRunInSim $ do
        withSimulatedChainAndNetwork $ \chain -> do
          chainHistoryRef <- newTVarIO []
          confirmedSnap1Ref <- newTVarIO (Nothing :: Maybe (ConfirmedSnapshot SimpleTx))

          withHydraNode carolSk [alice, bob] chain $ \nCarol ->
            withHydraNode bobSk [alice, carol] chain $ \nBob -> do
              -- alice-mirror: second node with aliceSk, acts as alice when alice is offline
              withHydraNode aliceSk [bob, carol] chain $ \nAliceMirror -> do
                withHydraNode aliceSk [bob, carol] chain $ \nAlice -> do
                  -- Bob sends Init → parties = [bob, alice, carol]
                  send nBob Init
                  waitUntil [nAlice, nAliceMirror, nBob, nCarol] $
                    HeadIsOpen{headId = testHeadId, parties = fromList [bob, alice, carol]}

                  -- Snapshot 1: bob is leader (sn=1, (0) mod 3 = 0 = bob's index)
                  let tx1 = aValidTx 42
                  send nBob (NewTx tx1)
                  waitUntilMatch [nAlice, nAliceMirror, nBob, nCarol] $ \case
                    SnapshotConfirmed{snapshot = Snapshot{number}} -> guard (number == 1)
                    _ -> Nothing

                  -- Capture chain history and alice's confirmed state before going offline
                  hist <- getChainHistory chain
                  atomically $ writeTVar chainHistoryRef hist
                  snap1 <- getConfirmedSnapshotFromNode nAlice
                  atomically $ writeTVar confirmedSnap1Ref (Just snap1)
                -- Alice exits here — she is now "offline"; alice-mirror still running

                -- Snapshot 2: alice is leader (sn=2, (1) mod 3 = 1 = alice's index).
                -- alice-mirror acts as alice and signs on her behalf.
                let tx2 = aValidTx 43
                send nBob (NewTx tx2)
                waitUntilMatch [nAliceMirror, nBob, nCarol] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{number}} -> guard (number == 2)
                  _ -> Nothing
              -- Alice-mirror exits here — both alice instances are now offline

              -- Snapshot 3: carol is leader (sn=3, (2) mod 3 = 2 = carol's index).
              -- Only bob + carol can sign; snapshot is stuck without alice.
              let tx3 = aValidTx 44
              send nBob (NewTx tx3)

              -- Alice restarts: she only has her own stale state (snapshot 1).
              -- She missed snapshot 2 which alice-mirror confirmed.
              chainHistory <- readTVarIO chainHistoryRef
              Just confirmedSnap1 <- readTVarIO confirmedSnap1Ref

              withHydraNode aliceSk [bob, carol] chain $ \nAliceNew -> do
                -- Replay chain events to bring new alice from Idle → Open
                mapM_ (injectChainEvent nAliceNew) chainHistory
                waitUntil [nAliceNew] $
                  HeadIsOpen{headId = testHeadId, parties = fromList [bob, alice, carol]}

                -- Side-load alice's last known snapshot (snapshot 1 — stale!).
                -- She doesn't know about snapshot 2, which alice-mirror confirmed.
                send nAliceNew (SideLoadSnapshot confirmedSnap1)
                waitUntilMatch [nAliceNew] $ \case
                  SnapshotSideLoaded{snapshotNumber} -> guard (snapshotNumber == 1)
                  _ -> Nothing

                -- Inject the pending ReqSn from carol (leader for sn=3).
                -- Alice has seenSn=1, but sn=3 requires seenSn=2 → ReqSnNumberInvalid.
                -- She cannot sign → snapshot 3 stays pending → bob never sees
                -- SnapshotConfirmed(3).
                injectNetworkInput nAliceNew carol (ReqTx tx3)
                injectNetworkInput nAliceNew carol (ReqSn 0 3 [44] Nothing Nothing)

                -- BUG: bob should see SnapshotConfirmed for snapshot 3 but never does,
                -- because alice can't sign a snapshot that skips over snapshot 2.
                waitUntilMatch [nBob] $ \case
                  SnapshotConfirmed{snapshot = Snapshot{number}} -> guard (number == 3)
                  _ -> Nothing

-- | Wait for some output at some node(s) to be produced /eventually/. See
-- 'waitUntilMatch' for how long it waits.
waitUntil ::
  (HasCallStack, MonadThrow m, MonadAsync m, MonadTimer m, MonadLabelledSTM m, IsChainState tx) =>
  [TestHydraClient tx m] ->
  ServerOutput tx ->
  m ()
waitUntil nodes expected =
  waitUntilMatch nodes $ guard . (expected ==)

-- | Wait for a server output to match some predicate /eventually/. If a client
-- message is received instead, this fails. This will not wait forever, but for
-- a long time (1 month) to get a nice error location. Should not be an issue
-- when used within `shouldRunInSim`, this was even 1000 years before - but we
-- since we are having the protocol produce 'Tick' events constantly this would
-- be fully simulated to the end.
waitUntilMatch ::
  (Show (ServerOutput tx), HasCallStack, MonadThrow m, MonadAsync m, MonadTimer m, MonadLabelledSTM m, Eq a, Show a, IsChainState tx) =>
  [TestHydraClient tx m] ->
  (ServerOutput tx -> Maybe a) ->
  m a
waitUntilMatch nodes predicate = do
  seenMsgs <- newLabelledTVarIO "wait-until-seen-msgs" []
  timeout threeDays (forConcurrently (zip [Node 1 ..] nodes) $ go seenMsgs) >>= \case
    Just [] -> failure "waitUntilMatch no results"
    Just (x : xs)
      | all (== x) xs -> pure x
      | otherwise -> failure . toString $ unlines ["waitUntilMatch encountered inconsistent results:", show (x : xs)]
    Nothing -> do
      msgs <- readTVarIO seenMsgs
      failure $
        toString $
          unlines
            [ "waitUntilMatch did not match a message on all nodes (" <> show (length nodes) <> ") within " <> show threeDays <> ", seen messages:"
            , unlines (show <$> msgs)
            ]
 where
  go seenOutputs (nid, n) =
    raceLabelled ("wait-for-next-msg", waitForNextMessage n) ("wait-for-next", waitForNext n) >>= \case
      -- A rejected increment/decrement submission is deliberate protocol noise:
      -- settlements are re-posted after rollbacks erring towards posting (see
      -- 'maybeRepostIncrementTx') and a re-post can race a re-landed original.
      -- Keep waiting instead of failing the whole wait on it.
      Left PostTxOnChainFailed{postChainTx = IncrementTx{}} -> go seenOutputs (nid, n)
      Left PostTxOnChainFailed{postChainTx = DecrementTx{}} -> go seenOutputs (nid, n)
      -- A close can race an unresolved settlement (e.g. increment observed
      -- while the snapshot has not confirmed locally yet) and fail on-chain;
      -- clients retry it (see the model's 'performClose'). Keep waiting.
      Left PostTxOnChainFailed{postChainTx = CloseTx{}} -> go seenOutputs (nid, n)
      Left msg -> failure $ "waitUntilMatch received unexpected client message: " <> show msg
      Right out -> do
        atomically (modifyTVar' seenOutputs ((nid, out) :))
        case predicate out of
          Just x -> pure x
          Nothing -> go seenOutputs (nid, n)

  threeDays = 3600 * 24 * 3

newtype NodeId = Node Natural
  deriving stock (Show)
  deriving newtype (Enum)

-- XXX: The names of the following handles and functions are confusing.

-- | A thin client layer around 'HydraNode' to be interact with it through
-- 'send', 'waitForNext', access all outputs and inject events through the test
-- chain.
data TestHydraClient tx m = TestHydraClient
  { send :: ClientInput tx -> m ()
  , waitForNext :: m (ServerOutput tx)
  , waitForNextMessage :: m (ClientMessage tx)
  , injectChainEvent :: ChainEvent tx -> m ()
  , injectNetworkInput :: Party -> Message tx -> m ()
  , serverOutputs :: m [ServerOutput tx]
  , queryState :: m (NodeState tx)
  }

-- | A simulated chain that just echoes 'PostChainTx' as 'Observation's of
-- 'OnChainTx' onto all connected nodes. It can also 'rollbackAndForward' any
-- number of these "transactions".
data SimulatedChainNetwork tx m = SimulatedChainNetwork
  { connectNode :: DraftHydraNode tx m -> m (HydraNode tx m)
  , tickThread :: Async m ()
  , rollbackAndForward :: Natural -> m ()
  , rollbackAndFork :: Natural -> RequeueMode -> m ()
  -- ^ Rollback the given number of blocks and continue on a divergent fork:
  -- the rolled-back blocks are dropped instead of re-served. The
  -- 'RequeueMode' says which of their transactions are re-submitted (mempool
  -- re-inclusion on a real chain switch); the others are gone for good and
  -- only transactions (re-)posted by the nodes make it onto the new chain.
  , simulateDeposit :: HeadId -> UTxOType tx -> UTCTime -> m (TxIdType tx)
  , closeWithInitialSnapshot :: Party -> m ()
  , getChainHistory :: m [ChainEvent tx]
  }

-- | Which transactions erased by a fork ('rollbackAndFork') are re-submitted
-- and re-land on the new chain, as a mempool would re-include them.
data RequeueMode
  = -- | Every erased transaction re-lands.
    RequeueAll
  | -- | Only deposit transactions re-land. They are independent of the head
    -- and stay valid on the new chain, while the head's own settlement
    -- transactions (increment, decrement, close, ...) were built on a head
    -- output that no longer exists and are dropped. This is the realistic
    -- case for a fork erasing settlements.
    RequeueDeposits
  | -- | Nothing re-lands.
    RequeueNone
  deriving stock (Eq, Show, Generic)

dummySimulatedChainNetwork :: SimulatedChainNetwork tx m
dummySimulatedChainNetwork =
  SimulatedChainNetwork
    { connectNode = error "connectNode"
    , tickThread = error "tickThread"
    , rollbackAndForward = error "rollbackAndForward"
    , rollbackAndFork = error "rollbackAndFork"
    , simulateDeposit = error "simulateDeposit"
    , closeWithInitialSnapshot = error "closeWithInitialSnapshot"
    , getChainHistory = error "getChainHistory"
    }

-- | With-pattern wrapper around 'simulatedChainAndNetwork' which does 'cancel'
-- the 'tickThread'. Also, this will fix tx to 'SimpleTx' so that it can pick an
-- initial chain state to play back to our test nodes.
-- NOTE: The simulated network has a block time of 20 (simulated) seconds.
withSimulatedChainAndNetwork ::
  (MonadTime m, MonadDelay m, MonadAsync m, MonadThrow m, MonadLabelledSTM m) =>
  (SimulatedChainNetwork SimpleTx m -> m a) ->
  m a
withSimulatedChainAndNetwork = withSimulatedChainAndSlowNetwork 0 0

withSimulatedChainAndNetworkWithholdingAckSn ::
  (MonadTime m, MonadDelay m, MonadAsync m, MonadThrow m, MonadLabelledSTM m) =>
  Party ->
  (SimulatedChainNetwork SimpleTx m -> m a) ->
  m a
withSimulatedChainAndNetworkWithholdingAckSn dishonest =
  withSimulatedChainAndNetworkWithholdingAckSnFrom dishonest 1

-- | Like 'withSimulatedChainAndNetworkWithholdingAckSn', but the dishonest
-- party acks like everyone else up to the given snapshot number and withholds
-- from that snapshot on.
withSimulatedChainAndNetworkWithholdingAckSnFrom ::
  (MonadTime m, MonadDelay m, MonadAsync m, MonadThrow m, MonadLabelledSTM m) =>
  Party ->
  SnapshotNumber ->
  (SimulatedChainNetwork SimpleTx m -> m a) ->
  m a
withSimulatedChainAndNetworkWithholdingAckSnFrom dishonest fromSnapshot =
  bracket
    (simulatedChainAndNetworkUsing (createNetworkWithholdingAckSn dishonest fromSnapshot) 0 SimpleChainState{slot = ChainSlot 0})
    (cancel . tickThread)

-- | Simulated chain and network that drops only the first matching message.
withSimulatedChainAndNetworkLosingFirst ::
  (MonadTime m, MonadDelay m, MonadAsync m, MonadThrow m, MonadLabelledSTM m) =>
  (Party -> Party -> Message SimpleTx -> Bool) ->
  (SimulatedChainNetwork SimpleTx m -> m a) ->
  m a
withSimulatedChainAndNetworkLosingFirst matches action = do
  lost <- newLabelledTVarIO "sim-network-lost" False
  bracket
    (simulatedChainAndNetworkUsing (createNetworkLosingFirst lost matches) 0 SimpleChainState{slot = ChainSlot 0})
    (cancel . tickThread)
    action

-- | Simulated chain and network where the network and/or chain observations
-- can be delivered with a configurable delay. Handy to reproduce race
-- conditions related to message ordering.
withSimulatedChainAndSlowNetwork ::
  (MonadTime m, MonadDelay m, MonadAsync m, MonadThrow m, MonadLabelledSTM m) =>
  -- | Network message delay
  DiffTime ->
  -- | Chain observation delay
  DiffTime ->
  (SimulatedChainNetwork SimpleTx m -> m a) ->
  m a
withSimulatedChainAndSlowNetwork networkDelay chainDelay =
  bracket
    (simulatedChainAndNetworkUsing (createMockNetworkWithDelay networkDelay) chainDelay initialChainState)
    (cancel . tickThread)
 where
  initialChainState = SimpleChainState{slot = ChainSlot 0}

-- | Like 'simulatedChainAndNetwork' but accepts a custom network factory and
-- an optional chain observation delay. When 'chainDelay' > 0, each chain event
-- is delivered to nodes asynchronously after that delay, allowing tests to
-- reproduce races where nodes observe the same on-chain event at different times.
simulatedChainAndNetworkUsing ::
  forall m.
  (MonadTime m, MonadDelay m, MonadAsync m, MonadLabelledSTM m) =>
  (DraftHydraNode SimpleTx m -> TVar m [HydraNode SimpleTx m] -> Network m (Message SimpleTx)) ->
  DiffTime ->
  ChainStateType SimpleTx ->
  m (SimulatedChainNetwork SimpleTx m)
simulatedChainAndNetworkUsing networkCallback chainDelay initialChainState = do
  history <- newLabelledTVarIO "sim-chain-history" []
  nodes <- newLabelledTVarIO "sim-chain-nodes" []
  nextTxId <- newLabelledTVarIO "sim-chain-next-txid" 10000
  localChainState <- newLocalChainState (initHistory initialChainState)
  tickThread <- asyncLabelled "sim-chain-tick" $ simulateTicks nodes localChainState
  pure $
    SimulatedChainNetwork
      { connectNode = \draftNode -> do
          let mockChain =
                Chain
                  { postTx = \tx -> do
                      now <- getCurrentTime
                      -- Only observe "after one block"
                      void . asyncLabelled "sim-chain-post-tx" $ do
                        threadDelay blockTime
                        createAndYieldEvent nodes history localChainState $ toOnChainTx now tx
                  , draftDepositTx = \_ -> error "unexpected call to draftDepositTx"
                  , submitTx = \_ -> error "unexpected call to submitTx"
                  }
              mockNetwork = networkCallback draftNode nodes
              mockServer :: Server tx m
              mockServer = Server{sendMessage = const $ pure ()}
          node <- connect mockChain mockNetwork mockServer draftNode
          atomically $ modifyTVar nodes (node :)
          pure node
      , tickThread
      , rollbackAndForward = rollbackAndForward nodes history localChainState
      , rollbackAndFork = \_ _ -> error "rollbackAndFork not implemented for simulatedChainAndNetwork"
      , simulateDeposit = \headId toDeposit deadline -> do
          created <- getCurrentTime
          depositTxId <- atomically $ stateTVar nextTxId (\i -> (i, i + 1))
          createAndYieldEvent nodes history localChainState $
            OnDepositTx{headId, deposited = toDeposit, created, deadline, depositTxId}
          pure depositTxId
      , closeWithInitialSnapshot = error "unexpected call to closeWithInitialSnapshot"
      , getChainHistory = reverse <$> readTVarIO history
      }
 where
  -- seconds
  blockTime = 20

  simulateTicks nodes localChainState = forever $ do
    threadDelay blockTime
    now <- getCurrentTime
    event <- atomically $ do
      cs <- getLatest localChainState
      -- XXX: This chain state (its point) does not correspond to 'now'
      pure $ Tick now (chainStatePoint cs)
    readTVarIO nodes >>= mapM_ (`handleChainEvent` event)

  createAndYieldEvent nodes history localChainState tx = do
    chainEvent <- atomically $ do
      cs <- getLatest localChainState
      let cs' = advanceSlot cs
      pushNew localChainState cs'
      pure $
        Observation
          { observedTx = tx
          , newChainState = cs'
          }
    recordAndYieldEvent nodes history chainEvent

  advanceSlot SimpleChainState{slot} = SimpleChainState{slot = nextChainSlot slot}

  recordAndYieldEvent ::
    TVar m [HydraNode tx m] ->
    TVar m [ChainEvent tx] ->
    ChainEvent tx ->
    m ()
  recordAndYieldEvent nodes history chainEvent = do
    ns <- atomically $ do
      modifyTVar' history (chainEvent :)
      readTVar nodes
    forM_ ns $ \n ->
      void . asyncLabelled "sim-chain-event" $ do
        threadDelay chainDelay
        handleChainEvent n chainEvent

  rollbackAndForward ::
    IsChainState tx =>
    TVar m [HydraNode tx m] ->
    TVar m [ChainEvent tx] ->
    LocalChainState m tx ->
    Natural ->
    m ()
  rollbackAndForward nodes history localChainState steps = do
    -- Split the history after given steps
    (toReplay, kept) <- atomically $ do
      (toReplay, kept) <- splitAt (fromIntegral steps) <$> readTVar history
      writeTVar history kept
      pure (reverse toReplay, kept)
    -- Determine the new (last kept one) chainstate
    let chainSlot =
          maybe (ChainSlot 0) NE.head $
            nonEmpty $
              map
                ( \case
                    Observation{newChainState} -> chainStateSlot newChainState
                    _NoObservation -> error "unexpected non-observation ChainEvent"
                )
                kept
    rolledBackChainState <- atomically $ rollback localChainState chainSlot
    -- Yield rollback events
    ns <- readTVarIO nodes
    chainTime <- getCurrentTime
    forM_ ns $ \n -> handleChainEvent n Rollback{chainTime, rolledBackChainState}
    -- Re-play the observation events
    forM_ toReplay $ \ev ->
      recordAndYieldEvent nodes history ev

handleChainEvent :: HydraNode tx m -> ChainEvent tx -> m ()
handleChainEvent HydraNode{inputQueue} = enqueue inputQueue . ChainInput

-- | A network where the given party never delivers its 'AckSn' to peers. The
-- party still receives its own AckSn, so it can complete the multisignature
-- locally and post the increment/decrement, while the other nodes remain one
-- signature short.
createNetworkWithholdingAckSn ::
  MonadAsync m =>
  Party ->
  -- | First snapshot number the dishonest party withholds its 'AckSn' for.
  SnapshotNumber ->
  DraftHydraNode tx m ->
  TVar m [HydraNode tx m] ->
  Network m (Message tx)
createNetworkWithholdingAckSn dishonest fromSnapshot node nodes =
  Network{broadcast}
 where
  broadcast msg = do
    allNodes <- readTVarIO nodes
    forM_ allNodes $ \HydraNode{inputQueue, env = Environment{party = receiver}} ->
      case msg of
        AckSn{snapshotNumber}
          | sender == dishonest && receiver /= dishonest && snapshotNumber >= fromSnapshot -> pure ()
        _ -> enqueue inputQueue $ mkNetworkInput sender msg

  DraftHydraNode{env = Environment{party = sender}} = node

isReqTx :: Message tx -> Bool
isReqTx = \case
  ReqTx{} -> True
  _ -> False

isAckSn :: Message tx -> Bool
isAckSn = \case
  AckSn{} -> True
  _ -> False

-- | A network that drops only the first matching message.
createNetworkLosingFirst ::
  MonadAsync m =>
  TVar m Bool ->
  (Party -> Party -> Message tx -> Bool) ->
  DraftHydraNode tx m ->
  TVar m [HydraNode tx m] ->
  Network m (Message tx)
createNetworkLosingFirst lost matches node nodes =
  Network{broadcast}
 where
  broadcast msg = do
    allNodes <- readTVarIO nodes
    forM_ allNodes $ \HydraNode{inputQueue, env = Environment{party = receiver}} -> do
      drop' <-
        if matches sender receiver msg
          then atomically $ not <$> stateTVar lost (,True)
          else pure False
      unless drop' . enqueue inputQueue $ mkNetworkInput sender msg

  DraftHydraNode{env = Environment{party = sender}} = node

-- | Delivers messages asynchronously after a
-- configurable delay. When the delay exceeds the chain's block time (20s),
-- on-chain events arrive at nodes before network echoes, reproducing
-- version-race conditions seen in production.
createMockNetworkWithDelay ::
  (MonadAsync m, MonadDelay m) =>
  DiffTime ->
  DraftHydraNode tx m ->
  TVar m [HydraNode tx m] ->
  Network m (Message tx)
createMockNetworkWithDelay networkDelay node nodes =
  Network{broadcast}
 where
  broadcast msg = do
    allNodes <- readTVarIO nodes
    forM_ allNodes $ \HydraNode{inputQueue} ->
      void . async $ do
        threadDelay networkDelay
        enqueue inputQueue $ mkNetworkInput sender msg

  DraftHydraNode{env = Environment{party = sender}} = node

-- | Derive an 'OnChainTx' from 'PostChainTx' to simulate a "perfect" chain.
-- NOTE: This implementation announces hard-coded contestationDeadlines. Also,
-- all heads will have the same 'headId' and 'headSeed'.
toOnChainTx :: IsTx tx => UTCTime -> PostChainTx tx -> OnChainTx tx
toOnChainTx now = \case
  InitTx{participants, headParameters} ->
    OnInitTx{headId = testHeadId, headSeed = testHeadSeed, headParameters, participants}
  RecoverTx{headId, recoverTxId, recoverUTxO} ->
    OnRecoverTx{headId, recoveredTxId = recoverTxId, recoveredUTxO = recoverUTxO}
  IncrementTx{headId, incrementingSnapshot, depositTxId} ->
    OnIncrementTx
      { headId
      , newVersion = version + 1
      , depositTxId
      , snapshotNumber = number
      , signatures = confirmedSignatures incrementingSnapshot
      }
   where
    Snapshot{version, number} = getSnapshot incrementingSnapshot
  DecrementTx{headId, decrementingSnapshot} ->
    OnDecrementTx
      { headId
      , newVersion = version + 1
      , distributedUTxO = fromMaybe mempty utxoToDecommit
      , snapshotNumber = number
      , signatures = confirmedSignatures decrementingSnapshot
      }
   where
    Snapshot{version, number, utxoToDecommit} = getSnapshot decrementingSnapshot
  CloseTx{closingSnapshot} ->
    OnCloseTx
      { headId = testHeadId
      , snapshotNumber = number (getSnapshot closingSnapshot)
      , contestationDeadline = addUTCTime (CP.toNominalDiffTime defaultContestationPeriod) now
      , signatures = confirmedSignatures closingSnapshot
      }
  ContestTx{headId, contestingSnapshot} ->
    OnContestTx
      { headId
      , snapshotNumber = number (getSnapshot contestingSnapshot)
      , contestationDeadline = addUTCTime (CP.toNominalDiffTime defaultContestationPeriod) now
      , signatures = confirmedSignatures contestingSnapshot
      }
  FanoutTx{utxo, utxoToCommit, utxoToDecommit} ->
    OnFanoutTx{headId = testHeadId, fanoutUTxO = combinedUTxO utxo utxoToCommit utxoToDecommit}
  PartialFanoutTx{utxoToDistribute} ->
    OnPartialFanoutTx{headId = testHeadId, distributedOutputs = utxoToDistribute}
  FinalPartialFanoutTx{utxoToDistribute} ->
    OnFanoutTx{headId = testHeadId, fanoutUTxO = utxoToDistribute}

newDeadlineFarEnoughFromNow :: MonadTime m => m UTCTime
newDeadlineFarEnoughFromNow =
  addUTCTime (ActivationDelay.toNominalDiffTime defaultDepositActivation + 2 * DP.toNominalDiffTime defaultDepositPeriod)
    <$> getCurrentTime

nothingHappensFor ::
  (MonadTimer m, MonadThrow m, IsChainState tx) =>
  TestHydraClient tx m ->
  NominalDiffTime ->
  m ()
nothingHappensFor node secs =
  timeout (realToFrac secs) (waitForNext node) >>= (`shouldBe` Nothing)

withHydraNode ::
  forall s a.
  Secret (SigningKey HydraKey) ->
  [Party] ->
  SimulatedChainNetwork SimpleTx (IOSim s) ->
  (TestHydraClient SimpleTx (IOSim s) -> IOSim s a) ->
  IOSim s a
withHydraNode signingKey otherParties chain action = do
  withHydraNode' defaultDepositPeriod signingKey otherParties chain action

withHydraNode' ::
  DepositPeriod ->
  Secret (SigningKey HydraKey) ->
  [Party] ->
  SimulatedChainNetwork SimpleTx (IOSim s) ->
  (TestHydraClient SimpleTx (IOSim s) -> IOSim s b) ->
  IOSim s b
withHydraNode' dp signingKey otherParties chain action = do
  outputs <- newLabelledTQueueIO "hydra-node-outputs"
  messages <- newLabelledTQueueIO "hydra-node-messages"
  outputHistory <- newLabelledTVarIO "hydra-node-output-history" mempty
  let initialChainState = SimpleChainState{slot = ChainSlot 0}
  node@HydraNode{nodeStateHandler = NodeStateHandler{queryNodeState}} <-
    createHydraNode
      traceInIOSim
      simpleLedger
      initialChainState
      signingKey
      otherParties
      outputs
      messages
      outputHistory
      chain
      defaultContestationPeriod
      dp
  withAsyncLabelled ("run-hydra-node", runHydraNode node) $ \_ -> do
    -- await for the node to be in sync with the chain
    atomically $ do
      st <- queryNodeState
      case st of
        NodeInSync{} -> pure ()
        _ -> retry
    action (createTestHydraClient outputs messages outputHistory node)

createTestHydraClient ::
  MonadSTM m =>
  TQueue m (ServerOutput tx) ->
  TQueue m (ClientMessage tx) ->
  TVar m [ServerOutput tx] ->
  HydraNode tx m ->
  TestHydraClient tx m
createTestHydraClient outputs messages outputHistory HydraNode{inputQueue, nodeStateHandler} =
  TestHydraClient
    { send = enqueue inputQueue . ClientInput
    , waitForNext = atomically (readTQueue outputs)
    , waitForNextMessage = atomically (readTQueue messages)
    , injectChainEvent = enqueue inputQueue . ChainInput
    , injectNetworkInput = \sender msg -> enqueue inputQueue (mkNetworkInput sender msg)
    , serverOutputs = reverse <$> readTVarIO outputHistory
    , queryState = atomically (queryNodeState nodeStateHandler)
    }

createHydraNode ::
  (IsChainState tx, MonadDelay m, MonadAsync m, MonadLabelledSTM m, MonadThrow m) =>
  Tracer m (HydraNodeLog tx) ->
  Ledger tx ->
  ChainStateType tx ->
  Secret (SigningKey HydraKey) ->
  [Party] ->
  TQueue m (ServerOutput tx) ->
  TQueue m (ClientMessage tx) ->
  TVar m [ServerOutput tx] ->
  SimulatedChainNetwork tx m ->
  ContestationPeriod ->
  DepositPeriod ->
  m (HydraNode tx m)
createHydraNode tracer ledger chainState signingKey otherParties outputs messages outputHistory chain cp dp = do
  eventStore <- createMockEventStore
  createHydraNodeWithEventStore eventStore [] tracer ledger chainState signingKey otherParties outputs messages outputHistory chain cp dp

-- | Like 'createHydraNode', but on a caller-owned event store whose existing
-- events are passed explicitly (the 'EventSource' conduit needs
-- 'MonadUnliftIO', which IOSim does not provide): they are re-aggregated into
-- the initial node state, so creating a node on the store and events of a
-- stopped one recovers its state like fail-recovery would (no events yields
-- the initial state).
createHydraNodeWithEventStore ::
  (IsChainState tx, MonadDelay m, MonadAsync m, MonadLabelledSTM m, MonadThrow m) =>
  EventStore (StateEvent tx) m ->
  [StateEvent tx] ->
  Tracer m (HydraNodeLog tx) ->
  Ledger tx ->
  ChainStateType tx ->
  Secret (SigningKey HydraKey) ->
  [Party] ->
  TQueue m (ServerOutput tx) ->
  TQueue m (ClientMessage tx) ->
  TVar m [ServerOutput tx] ->
  SimulatedChainNetwork tx m ->
  ContestationPeriod ->
  DepositPeriod ->
  m (HydraNode tx m)
createHydraNodeWithEventStore EventStore{eventSource, eventSink} events tracer ledger chainState signingKey otherParties outputs messages outputHistory chain cp dp = do
  seenSnapshotVar <- newTVarIO Nothing
  let apiSink =
        mkEventSink
          ( \event@StateEvent{stateChanged} -> do
              mSeenSnapshot <- readTVarIO seenSnapshotVar
              atomically $ writeTVar seenSnapshotVar (updateSeenSnapshot mSeenSnapshot stateChanged)
              case mkTimedServerOutputFromStateEvent mSeenSnapshot event of
                Nothing -> pure ()
                Just TimedServerOutput{output} -> atomically $ do
                  writeTQueue outputs output
                  modifyTVar' outputHistory (output :)
          )
  -- NOTE: Not using 'hydrate' as it needs 'MonadUnliftIO' for the event source
  -- conduit, which IOSim does not provide. Re-aggregate the given events by
  -- folding them directly instead, and re-emit them to the API sink so the
  -- server output history (e.g. HeadIsOpen) is available like after a real
  -- fail-recovery.
  putEventsToSinks [apiSink] events
  let nodeState = foldl' (\s StateEvent{stateChanged} -> aggregateNodeState s stateChanged) (initNodeState chainState) events
  let chainStateHistory = foldl' (\h StateEvent{stateChanged} -> aggregateChainStateHistory h stateChanged) (initHistory chainState) events
  let lastEventId = getEventId <$> viaNonEmpty last events
  nodeStateHandler <- createNodeStateHandler lastEventId nodeState
  inputQueue <- createInputQueue
  networkOutbox <- newOutbox broadcastStallBounds "network-outbox"
  node <-
    connectNode
      chain
      DraftHydraNode
        { tracer
        , env
        , ledger
        , nodeStateHandler
        , inputQueue
        , eventSource
        , eventSinks = [apiSink, eventSink]
        , networkOutbox
        , chainStateHistory
        }
  pure $
    node
      { server =
          Server
            { sendMessage = atomically . writeTQueue messages
            }
      }
 where
  env =
    Environment
      { party
      , signingKey = signingKey
      , otherParties
      , contestationPeriod = cp
      , depositPeriod = dp
      , depositActivation = fromJust $ ActivationDelay.fromNominalDiffTime $ DP.toNominalDiffTime dp
      , unsyncedPeriod = defaultUnsyncedPeriodFor cp
      , participants
      , configuredPeers = ""
      }
  party = deriveParty signingKey

  -- NOTE: We use the hydra-keys as on-chain identities directly. This is fine
  -- as this is a simulated network.
  participants = deriveOnChainId <$> (party : otherParties)

openHead ::
  TestHydraClient SimpleTx (IOSim s) ->
  IOSim s ()
openHead n1 = do
  send n1 Init
  waitUntil [n1] $ HeadIsOpen{headId = testHeadId, parties = fromList [alice]}

openHead2 ::
  TestHydraClient SimpleTx (IOSim s) ->
  TestHydraClient SimpleTx (IOSim s) ->
  IOSim s ()
openHead2 n1 n2 = do
  send n1 Init
  waitUntil [n1, n2] $ HeadIsOpen{headId = testHeadId, parties = fromList [alice, bob]}

depositHead ::
  SimulatedChainNetwork SimpleTx (IOSim s) ->
  [TestHydraClient SimpleTx (IOSim s)] ->
  UTxOType SimpleTx ->
  IOSim s ()
depositHead chain clients utxo = do
  deadline <- newDeadlineFarEnoughFromNow
  txid <- simulateDeposit chain testHeadId utxo deadline
  waitUntilMatch clients $
    guard . \case
      CommitFinalized{depositTxId} -> depositTxId == txid
      _ -> False

headIsClosed :: HeadId -> ServerOutput tx -> Bool
headIsClosed hid = \case
  HeadIsClosed{headId} -> headId == hid
  _ -> False

assertHeadIsClosed :: (HasCallStack, MonadThrow m) => ServerOutput tx -> m ()
assertHeadIsClosed = \case
  HeadIsClosed{} -> pure ()
  _ -> failure "expected HeadIsClosed"

assertHeadIsClosedWith :: (HasCallStack, MonadThrow m) => SnapshotNumber -> ServerOutput tx -> m ()
assertHeadIsClosedWith expectedSnapshotNumber = \case
  HeadIsClosed{snapshotNumber} -> do
    snapshotNumber `shouldBe` expectedSnapshotNumber
  _ -> failure "expected HeadIsClosed"

-- | Provide a quick and dirty way to label stuff from a signing key. Uses
-- the *verification* key (which is public) for the label, since 'Show' on a
-- 'SigningKey HydraKey' is forbidden by the type system.
shortLabel :: Secret (SigningKey HydraKey) -> String
shortLabel s =
  take 8 $ drop 2 $ show (getVerificationKey s)

-- | Get the head 'UTxO' from open 'HeadState'.
getHeadUTxO :: HeadState tx -> Maybe (UTxOType tx)
getHeadUTxO = \case
  Open OpenState{coordinatedHeadState = CoordinatedHeadState{localUTxO}} -> Just localUTxO
  _ -> Nothing

-- | Get the latest confirmed snapshot from an open node, failing if the node
-- is not in an open state.
getConfirmedSnapshotFromNode ::
  (HasCallStack, MonadThrow m) =>
  TestHydraClient tx m ->
  m (ConfirmedSnapshot tx)
getConfirmedSnapshotFromNode node = do
  st <- queryState node
  case headState st of
    Open OpenState{coordinatedHeadState = CoordinatedHeadState{confirmedSnapshot}} ->
      pure confirmedSnapshot
    _ -> failure "getConfirmedSnapshotFromNode: node is not in Open state"
