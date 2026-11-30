{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}
{-# OPTIONS_GHC -Wno-unused-do-bind #-}

module Hydra.HeadLogicSnapshotSpec where

import Hydra.Prelude hiding (label)
import Test.Hydra.Prelude (Arbitrary (arbitrary), Spec, describe, expectationFailure, it, parallel, prop, shouldBe)

import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Hydra.HeadLogicSpec (StepState, getState, hasEffect, hasEffectSatisfying, hasNoEffectSatisfying, inOpenState, inOpenState', nowFromSlot, receiveMessage, receiveMessageFrom, runHeadLogic, step, withAccumulators)
import Hydra.Ledger.Simple (SimpleTx (..), SimpleTxOut (unSimpleTxOut), simpleLedger)
import Hydra.Network.Message (Message (..))
import Hydra.Node.Environment (Environment (..))
import Hydra.Node.HeadLogic (CoordinatedHeadState (..), Effect (..), HeadState (..), OpenState (OpenState), Outcome (Continue), SeenSnapshot (..), aggregateState, coordinatedHeadState, isLeader, mkSeenSnapshot, update)
import Hydra.Node.State (ChainPointTime (..), NodeState (..), initialChainTime)
import Hydra.Options (defaultContestationPeriod, defaultDepositActivation, defaultDepositPeriod, defaultUnsyncedPeriod)
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.Crypto (aggregate, sign)
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.IsTx (IsTx (..), UTxOType, txId)
import Hydra.Tx.Party (Party, deriveParty)
import Hydra.Tx.Snapshot (ConfirmedSnapshot (..), Snapshot (..), SnapshotNumber, SnapshotVersion, getSnapshot)
import Test.Hydra.Ledger.Simple (aValidTx, utxoRef)
import Test.Hydra.Tx.Fixture (
  alice,
  aliceSk,
  bob,
  bobSk,
  carol,
  carolSk,
  deriveOnChainId,
  testHeadId,
 )
import Test.QuickCheck (Property, conjoin, counterexample, forAll, (===), (==>))

spec :: Spec
spec = do
  parallel $ do
    let threeParties = [alice, bob, carol]
        u0 = mempty
        envFor signingKey =
          let party = deriveParty signingKey
              otherParties = List.delete party threeParties
           in Environment
                { party
                , signingKey
                , otherParties
                , contestationPeriod = defaultContestationPeriod
                , depositPeriod = defaultDepositPeriod
                , depositActivation = defaultDepositActivation
                , unsyncedPeriod = defaultUnsyncedPeriod
                , participants = deriveOnChainId <$> threeParties
                , configuredPeers = ""
                , configuredPolicy = Nothing
                }

    let coordinatedHeadState =
          CoordinatedHeadState
            { localUTxO = mempty
            , allTxs = mempty
            , localTxs = mempty
            , confirmedSnapshot = InitialSnapshot testHeadId
            , seenSnapshot = NoSeenSnapshot
            , currentDepositTxId = Nothing
            , decommitTx = Nothing
            , version = 0
            , finalizedCommit = Nothing
            , finalizedDecommit = Nothing
            }
    let sendReqSn :: Effect tx -> Bool
        sendReqSn = \case
          NetworkEffect ReqSn{} -> True
          _ -> False
    let snapshot1 = testSnapshot 1 0 [] mempty

    let ackFrom sk vk = receiveMessageFrom vk $ AckSn (sign sk snapshot1) 1

    describe "Generic Snapshot property" $ do
      prop "there's always a leader for every snapshot number" prop_thereIsAlwaysALeader

    describe "SeenSnapshot" $ do
      it "forcing to WHNF does not compute the signable bytes" $ do
        -- State hydration folds every historical NodeState to WHNF; a strict
        -- signing-byte cache would recompute one accumulator commitment per
        -- replayed SnapshotRequested event. This throws if the field ever
        -- loses its laziness annotation.
        let poisoned =
              (testSnapshot 1 0 [] mempty :: Snapshot SimpleTx)
                { accumulator = error "signing bytes forced during WHNF"
                , appliedAccumulator = error "signing bytes forced during WHNF"
                }
        mkSeenSnapshot poisoned mempty `seq` pure @IO ()

    describe "On ReqTx" $ do
      prop "requests snapshots in a single-member Head according to decommit settlement" prop_singleMemberHeadSnapshotOnReqTx

      it "sends ReqSn when leader and no snapshot in flight" $ do
        let tx = aValidTx 1
            s0 = inOpenState' [alice, bob] coordinatedHeadState
        now <- nowFromSlot (currentSlot . chainPointTime $ s0)
        let outcome = update (envFor aliceSk) simpleLedger now s0 $ receiveMessage $ ReqTx tx

        outcome
          `hasEffect` NetworkEffect (ReqSn 0 1 [txId tx] Nothing Nothing)

      it "does NOT send ReqSn when we are NOT the leader even if no snapshot in flight" $ do
        let tx = aValidTx 1
            st = coordinatedHeadState{localTxs = pure tx}
            s0 = inOpenState' [alice, bob] st
        now <- nowFromSlot (currentSlot . chainPointTime $ s0)
        let outcome = update (envFor bobSk) simpleLedger now s0 $ receiveMessageFrom bob $ ReqTx tx

        outcome `hasNoEffectSatisfying` sendReqSn

      it "does NOT send ReqSn when we are the leader but snapshot in flight" $ do
        let tx = aValidTx 1
            sn1 = testSnapshot 1 1 [] u0 :: Snapshot SimpleTx
            st = coordinatedHeadState{seenSnapshot = mkSeenSnapshot sn1 mempty}
            s0 = inOpenState' [alice, bob] st
        now <- nowFromSlot (currentSlot . chainPointTime $ s0)
        let outcome = update (envFor aliceSk) simpleLedger now s0 $ receiveMessage $ ReqTx tx

        outcome `hasNoEffectSatisfying` sendReqSn

      it "updates seenSnapshot state when sending ReqSn" $ do
        let tx = aValidTx 1
            st = inOpenState' threeParties coordinatedHeadState
            st' =
              inOpenState' threeParties $
                coordinatedHeadState
                  { localTxs = pure tx
                  , allTxs = Map.singleton (txId tx) tx
                  , localUTxO = u0 <> utxoRef (txId tx)
                  , seenSnapshot = RequestedSnapshot{lastSeen = 0, requested = 1}
                  }

        actualState <- runHeadLogic (envFor aliceSk) simpleLedger st $ do
          step $ receiveMessage $ ReqTx tx
          getState
        actualState `shouldBe` st'

    describe "On AckSn" $ do
      let bobEnv = envFor bobSk

      it "sends ReqSn  when leader and there are seen transactions" $ do
        headState <- runHeadLogic bobEnv simpleLedger (inOpenState threeParties) $ do
          step (receiveMessage $ ReqSn 0 1 [] Nothing Nothing)
          step (receiveMessageFrom carol $ ReqTx $ aValidTx 1)
          step (ackFrom carolSk carol)
          step (ackFrom aliceSk alice)
          getState

        now <- nowFromSlot (currentSlot . chainPointTime $ headState)
        update bobEnv simpleLedger now headState (ackFrom bobSk bob)
          `hasEffectSatisfying` sendReqSn

      it "does NOT send ReqSn when we are the leader but there are NO seen transactions" $ do
        headState <- runHeadLogic bobEnv simpleLedger (inOpenState threeParties) $ do
          step (receiveMessage $ ReqSn 0 1 [] Nothing Nothing)
          step (ackFrom carolSk carol)
          step (ackFrom aliceSk alice)
          getState

        now <- nowFromSlot (currentSlot . chainPointTime $ headState)
        update bobEnv simpleLedger now headState (ackFrom bobSk bob)
          `hasNoEffectSatisfying` sendReqSn

      it "does NOT send ReqSn when we are NOT the leader but there are seen transactions" $ do
        let
          notLeaderEnv = envFor carolSk

        let initiateSigningASnapshot :: (MonadState (StepState SimpleTx) m, MonadTime m) => Party -> m (Outcome SimpleTx)
            initiateSigningASnapshot actor =
              step (receiveMessageFrom actor $ ReqSn 0 1 [] Nothing Nothing)
            newTxBeforeSnapshotAcknowledged =
              step (receiveMessageFrom carol $ ReqTx $ aValidTx 1)

        headState <- runHeadLogic notLeaderEnv simpleLedger (inOpenState threeParties) $ do
          initiateSigningASnapshot alice
          step (ackFrom carolSk carol)
          newTxBeforeSnapshotAcknowledged
          step (ackFrom aliceSk alice)
          getState

        now <- nowFromSlot (currentSlot . chainPointTime $ headState)
        let everybodyAcknowledged = update notLeaderEnv simpleLedger now headState $ ackFrom bobSk bob
        everybodyAcknowledged `hasNoEffectSatisfying` sendReqSn

      it "updates seenSnapshot state when sending ReqSn" $ do
        nodeState <- runHeadLogic bobEnv simpleLedger (inOpenState threeParties) $ do
          step (receiveMessage $ ReqSn 0 1 [] Nothing Nothing)
          step (receiveMessageFrom carol $ ReqTx $ aValidTx 1)
          step (ackFrom carolSk carol)
          step (ackFrom aliceSk alice)
          step (ackFrom bobSk bob)
          getState

        case headState nodeState of
          Open OpenState{coordinatedHeadState = CoordinatedHeadState{seenSnapshot = actualSnapshot}} ->
            actualSnapshot `shouldBe` RequestedSnapshot{lastSeen = 1, requested = 2}
          other -> expectationFailure $ "Expected to be in open state: " <> show other

prop_singleMemberHeadSnapshotOnReqTx :: SnapshotNumber -> SnapshotVersion -> UTxOType SimpleTx -> Property
prop_singleMemberHeadSnapshotOnReqTx offset version utxo =
  conjoin
    [ check "initial snapshot" (InitialSnapshot testHeadId) 0 Nothing [ReqSn 0 1 [txId tx] Nothing Nothing]
    , check "no decommit" (signed snapshot) version Nothing [ReqSn version (number + 1) [txId tx] Nothing Nothing]
    , check "carried decommit" (signed decommitSnapshot) version (Just decommit) [ReqSn version (number + 1) [txId tx] (Just decommit) Nothing]
    , check "settled decommit" (signed decommitSnapshot) (version + 1) Nothing [ReqSn (version + 1) (number + 1) [txId tx] Nothing Nothing]
    , check "missing decommit payload" (signed decommitSnapshot) version Nothing []
    ]
 where
  -- Every case has matching Head identity, signing contents and local ledger.
  -- Fresh output names keep collisions independent of settlement eligibility.
  fresh = maybe 0 ((+ 1) . unSimpleTxOut) (Set.lookupMax utxo)
  decommit = SimpleTx fresh (utxoRef fresh) (utxoRef $ fresh + 1)
  tx = aValidTx (fresh + 2)
  number = fromIntegral version + offset + 1
  snapshot = testSnapshot number version [] utxo
  decommitSnapshot = withAccumulators snapshot{utxoToDecommit = Just $ utxoFromTx decommit}
  signed :: Snapshot SimpleTx -> ConfirmedSnapshot SimpleTx
  signed value = ConfirmedSnapshot value (aggregate [sign aliceSk value])
  aliceEnv =
    Environment
      { party = alice
      , signingKey = aliceSk
      , otherParties = []
      , contestationPeriod = defaultContestationPeriod
      , depositPeriod = defaultDepositPeriod
      , depositActivation = defaultDepositActivation
      , unsyncedPeriod = defaultUnsyncedPeriod
      , participants = [deriveOnChainId alice]
      , configuredPeers = ""
      , configuredPolicy = Nothing
      }

  check name sn headVersion reservation expected =
    let seen = case sn of
          InitialSnapshot{} -> NoSeenSnapshot
          ConfirmedSnapshot value _ -> LastSeenSnapshot value.number
        st =
          CoordinatedHeadState
            { localUTxO = (getSnapshot sn).utxo
            , allTxs = mempty
            , localTxs = mempty
            , confirmedSnapshot = sn
            , seenSnapshot = seen
            , currentDepositTxId = Nothing
            , decommitTx = reservation
            , version = headVersion
            , finalizedCommit = Nothing
            , finalizedDecommit = Nothing
            }
        before = inOpenState' [alice] st
        outcome = update aliceEnv simpleLedger initialChainTime before $ receiveMessage $ ReqTx tx
     in counterexample (name <> ": " <> show outcome) $ case (outcome, headState $ aggregateState before outcome) of
          (Continue _ effects, Open OpenState{coordinatedHeadState = after}) ->
            conjoin
              [ [request | NetworkEffect request@ReqSn{} <- effects] === expected
              , after.localTxs === pure tx
              , after.seenSnapshot === case expected of
                  [] -> seen
                  _ -> RequestedSnapshot{lastSeen = (getSnapshot sn).number, requested = (getSnapshot sn).number + 1}
              ]
          _ -> counterexample "the valid transaction must be accepted" False

prop_thereIsAlwaysALeader :: Property
prop_thereIsAlwaysALeader =
  forAll arbitrary $ \sn ->
    forAll arbitrary $ \params@HeadParameters{parties} ->
      not (null parties) ==>
        any (\p -> isLeader params p sn) parties

testSnapshot ::
  forall tx.
  IsTx tx =>
  SnapshotNumber ->
  SnapshotVersion ->
  [tx] ->
  UTxOType tx ->
  Snapshot tx
testSnapshot number version confirmed utxo =
  let accumulator = Accumulator.buildFromUTxO utxo
   in Snapshot
        { headId = testHeadId
        , version
        , number
        , confirmed
        , utxo
        , utxoToCommit = mempty
        , utxoToDecommit = mempty
        , depositTxId = Nothing
        , accumulator
        , appliedAccumulator = accumulator
        }
