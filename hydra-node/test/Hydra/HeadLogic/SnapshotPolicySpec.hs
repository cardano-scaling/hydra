{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Hydra.HeadLogic.SnapshotPolicySpec (spec) where

import Cardano.Binary (decodeFull', serialize')
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Hydra.API.ClientInput qualified as Client
import Hydra.API.ServerOutput qualified as ServerOutput
import Hydra.Cardano.Api (verificationKeyHash)
import Hydra.HeadLogic.Cardano (cardanoSnapshotLimits)
import Hydra.HeadLogic.Error (LogicError (RequireFailed), RequirementFailure (ReqSnPolicyViolation))
import Hydra.HeadLogic.Input (Input (ClientInput, NetworkInput))
import Hydra.HeadLogic.Interpreter qualified as Interpreter
import Hydra.HeadLogic.Outcome (Effect (ClientEffect, NetworkEffect), Outcome (Continue, Error, Wait), StateChanged (SnapshotRequestDecided))
import Hydra.HeadLogic.Rules.Coordinated qualified as Staging
import Hydra.HeadLogic.Rules.Input qualified as Input
import Hydra.HeadLogic.Rules.Network.ReqSn qualified as ReqSn
import Hydra.HeadLogic.Rules.SnapshotPolicy qualified as Policy
import Hydra.HeadLogic.Snapshot.Cached qualified as Cached
import Hydra.HeadLogic.Snapshot.Request (DecommitStatus (..), SettlingCommit (ContinueCommit), nextSnapshotRequest, requestDepositTxId)
import Hydra.HeadLogic.State (CoordinatedHeadState (..), HeadState (Open), OpenState (..), SeenSnapshot (SeenSnapshot))
import Hydra.HeadLogic.State.Coordinated qualified as Coordinated
import Hydra.HeadLogic.Trace qualified as Trace
import Hydra.HeadLogic.Workflow qualified as Workflow
import Hydra.Ledger.Simple (SimpleTx (..), simpleLedger)
import Hydra.Network.Message (Message (AckSn, ReqSn, ReqTx), NetworkEvent (ReceivedMessage))
import Hydra.Node.HeadLogic (aggregateState)
import Hydra.Node.HeadLogic.Configuration qualified as Configuration
import Hydra.Node.State (Deposit (..), DepositStatus (Active), NodeState (chainPointTime, deposits, headState), initialChainTime, trackedFromPending)
import Hydra.Prelude
import Hydra.Tx (UTxOType)
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.Crypto (sign)
import Hydra.Tx.Snapshot (ConfirmedSnapshot (ConfirmedSnapshot), Snapshot (..), getSnapshot)
import Hydra.UserValidationRules (PolicyViolation (..), UserValidation (..), checkDepositSigners)
import Test.Hydra.HeadLogic.Interpreter (expectResult, testInterpreterConfig)
import Test.Hydra.HeadLogic.Scenario qualified as Scenario
import Test.Hydra.Ledger (utxoValidationWith)
import Test.Hydra.Ledger.Simple (utxoRef)
import Test.Hydra.Prelude (Spec, arbitrary, describe, generateWith, it, shouldBe, shouldSatisfy)
import Test.Hydra.Tx.Fixture (alice, aliceSk, bob, bobSk, carol, carolSk, testHeadId)
import Test.Hydra.Tx.Gen (genVerificationKey)

spec :: Spec
spec = describe "snapshot user policy" $ do
  it "checks local deposit witnesses when proposing and acknowledging a snapshot" $ do
    let client = verificationKeyHash (generateWith genVerificationKey 1)
        fuel = verificationKeyHash (generateWith genVerificationKey 2)
        txId = generateWith arbitrary 42
        validation = allowAll{validateDeposit = \_ -> checkDepositSigners (Set.singleton client) txId}
        rejected = DepositNotAllowed txId
        unauthorized = (depositFixture $ utxoRef 3){depositSigners = Set.singleton fuel}
        authorized = (depositFixture $ utxoRef 4){depositSigners = Set.fromList [fuel, client]}
        pending = Map.fromList [(7, unauthorized), (8, authorized)]
        proposal = Interpreter.runProgram (config $ Just validation) $ do
          request <- nextSnapshotRequest cardanoSnapshotLimits 0 Scenario.initialSnapshot mempty pending Nothing NoDecommit Nothing
          traverse_ (Staging.sendSnapshot $ Coordinated.start open) request
        follow identifier = runFollower validation args{ReqSn.depositTxId = Just identifier, ReqSn.pendingDeposits = pending}
    proposal
      `shouldBe` Continue
        [SnapshotRequestDecided 1]
        [ ClientEffect $ ServerOutput.DepositRejectedByPolicy testHeadId 1 7 rejected
        , NetworkEffect $ ReqSn 0 1 [] Nothing (Just 8)
        ]
    follow 7 `shouldBe` Error (RequireFailed $ ReqSnPolicyViolation 1 Nothing rejected)
    follow 8 `shouldSatisfy` acknowledged

  describe "policy regression" $ do
    it "prunes a transaction invalidated by a deposit snapshot and proposes independent work" $ do
      let active = utxoRef 1 <> utxoRef 2
          split = SimpleTx 10 (utxoRef 1) (utxoRef 3 <> utxoRef 4)
          independent = SimpleTx 11 (utxoRef 2) (utxoRef 5)
          previous = Scenario.initialSnapshot{utxo = active, accumulator = Accumulator.buildFromUTxO @SimpleTx active, appliedAccumulator = Accumulator.buildFromUTxO @SimpleTx active}
          os = Scenario.openState Scenario.initialNode
          initial = Scenario.initialNode{headState = Open os{coordinatedHeadState = os.coordinatedHeadState{localUTxO = active, confirmedSnapshot = ConfirmedSnapshot previous mempty}}}
          run = runInput (countPolicy 3)
          deliver node input = do
            let outcome = run node input
            outcome `shouldSatisfy` \case Continue{} -> True; _ -> False
            pure $ aggregateState node outcome
      admittedSplit <- deliver initial $ NetworkInput 2 $ ReceivedMessage alice $ ReqTx split
      admittedBoth <- deliver admittedSplit $ NetworkInput 2 $ ReceivedMessage alice $ ReqTx independent
      (Scenario.openState admittedBoth).coordinatedHeadState.localTxs `shouldBe` Seq.fromList [split, independent]
      let before = admittedBoth{deposits = trackedFromPending $ Map.singleton 7 $ depositFixture $ utxoRef 6}
          outcome = run before $ NetworkInput 2 $ ReceivedMessage alice $ ReqSn 0 1 [] Nothing (Just 7)
          requested = aggregateState before outcome
          after = (Scenario.openState requested).coordinatedHeadState
      outcome `shouldSatisfy` acknowledged
      after.localTxs `shouldBe` Seq.singleton independent
      Map.lookup 10 after.allTxs `shouldBe` Just split
      Map.lookup 11 after.allTxs `shouldBe` Just independent
      outcome `shouldSatisfy` \case
        Continue _ effects -> ClientEffect (ServerOutput.TxPrunedByPolicy testHeadId 1 10 (MaxUTxOCountExceeded 4 3)) `elem` effects
        _ -> False
      snapshot <- case after.seenSnapshot of
        SeenSnapshot seen _ -> pure $ Cached.snapshot seen
        _ -> fail "the deposit snapshot was not recorded"
      withAlice <- deliver requested $ NetworkInput 2 $ ReceivedMessage alice $ AckSn (sign aliceSk snapshot) 1
      withBob <- deliver withAlice $ NetworkInput 2 $ ReceivedMessage bob $ AckSn (sign bobSk snapshot) 1
      let confirmed = run withBob $ NetworkInput 2 $ ReceivedMessage carol $ AckSn (sign carolSk snapshot) 1
          current = (Scenario.openState $ aggregateState withBob confirmed).coordinatedHeadState
      (getSnapshot current.confirmedSnapshot).number `shouldBe` 1
      confirmed `shouldSatisfy` \case
        Continue _ effects -> NetworkEffect (ReqSn 0 2 [11] Nothing (Just 7)) `elem` effects
        _ -> False

    it "proposes ordinary transactions when a new deposit would invalidate an intermediate UTxO" $ do
      let previous = Scenario.initialSnapshot{utxo = utxoRef 1 <> utxoRef 2}
          split = SimpleTx 10 (utxoRef 1) (utxoRef 3 <> utxoRef 4)
          merge = SimpleTx 11 (utxoRef 3 <> utxoRef 4) (utxoRef 5)
          pending = Map.singleton 7 $ depositFixture $ utxoRef 6
          outcome = Interpreter.runProgram (config $ Just $ countPolicy 3) $ do
            request <- nextSnapshotRequest cardanoSnapshotLimits 0 previous (Seq.fromList [split, merge]) pending Nothing NoDecommit Nothing
            traverse_ Staging.broadcastSnapshot request
      outcome
        `shouldBe` Continue
          []
          [ ClientEffect $ ServerOutput.DepositRejectedByPolicy testHeadId 1 7 (MaxUTxOCountExceeded 4 3)
          , NetworkEffect $ ReqSn 0 1 [10, 11] Nothing Nothing
          ]

    it "broadcasts dependent client transactions before their inputs arrive and accepts them after retry" $ do
      let run = runInput (countPolicy 1)
          initial = Scenario.initialNode
          parentTx = Scenario.transactionOne
          childTx = Scenario.transactionTwo
      run initial (ClientInput $ Client.NewTx parentTx) `shouldBe` Continue [] [NetworkEffect $ ReqTx parentTx]
      run initial (ClientInput $ Client.NewTx childTx) `shouldBe` Continue [] [NetworkEffect $ ReqTx childTx]
      let early = run initial $ NetworkInput 2 $ ReceivedMessage bob $ ReqTx childTx
      early `shouldSatisfy` \case Wait{} -> True; _ -> False
      let waiting = aggregateState initial early
          appliedFirst = aggregateState waiting $ run waiting $ NetworkInput 2 $ ReceivedMessage bob $ ReqTx parentTx
          retried = run appliedFirst $ NetworkInput 1 $ ReceivedMessage bob $ ReqTx childTx
          after = (Scenario.openState $ aggregateState appliedFirst retried).coordinatedHeadState
      retried `shouldSatisfy` \case Continue{} -> True; _ -> False
      after.localTxs `shouldBe` Seq.fromList [parentTx, childTx]
      after.localUTxO `shouldBe` utxoRef 3

  it "preserves requests when no policy is configured" $
    result Nothing candidate{Policy.transactions = [Scenario.transactionOne]} `shouldBe` Right ()

  it "rejects a new deposit even when it bypasses earlier admission" $
    result (Just denyDeposits) candidate{Policy.deposit = Just (7, depositFixture (utxoRef 3))}
      `shouldBe` Left (Nothing, violation)

  it "preserves a confirmed deposit only for its matching ID, outputs and version" $ do
    let previous = Scenario.initialSnapshot{depositTxId = Just 7, utxoToCommit = Just $ utxoRef 3}
        carried = candidate{Policy.previous = previous, Policy.deposit = Just (7, depositFixture (utxoRef 3))}
    result (Just denyDeposits) carried `shouldBe` Right ()
    result (Just denyDeposits) carried{Policy.deposit = Just (8, depositFixture (utxoRef 3))} `shouldBe` Left (Nothing, violation)
    result (Just denyDeposits) carried{Policy.deposit = Just (7, depositFixture (utxoRef 4))} `shouldBe` Left (Nothing, violation)
    result (Just denyDeposits) carried{Policy.version = 1} `shouldBe` Left (Nothing, violation)

  it "checks decommit transaction rules and reports its transaction" $
    result (Just denyTransactions) candidate{Policy.decommit = Just Scenario.transactionOne}
      `shouldBe` Left (Just Scenario.transactionOne, violation)

  it "checks an empty snapshot and counts its reserved deposit outputs" $
    result (Just $ countPolicy 1) candidate{Policy.deposit = Just (7, depositFixture (utxoRef 3))}
      `shouldBe` Left (Nothing, MaxUTxOCountExceeded 2 1)

  it "excludes outgoing decommit outputs from the active count but checks their contents" $ do
    let request = candidate{Policy.decommit = Just Scenario.transactionOne}
        outgoingPolicy = allowAll{utxoValidation = utxoValidationWith $ \_ outgoing -> if outgoing == utxoRef 2 then Left violation else Right ()}
    result (Just $ countPolicy 0) request `shouldBe` Right ()
    result (Just outgoingPolicy) request `shouldBe` Left (Nothing, violation)

  it "does not apply a carried decommit again after an ordinary transaction spent its former input" $ do
    let previous = Scenario.initialSnapshot{utxo = utxoRef 3, utxoToDecommit = Just $ utxoRef 2}
        inspectUTxO = allowAll{utxoValidation = utxoValidationWith $ \active outgoing -> if active == utxoRef 3 && outgoing == utxoRef 2 then Right () else Left violation}
    result (Just inspectUTxO) candidate{Policy.previous = previous, Policy.decommit = Just Scenario.transactionOne} `shouldBe` Right ()

  it "allows the first transaction to repair an initially excessive UTxO count" $ do
    let previous = Scenario.initialSnapshot{utxo = utxoRef 1 <> utxoRef 2}
        merge = SimpleTx 9 (utxoRef 1 <> utxoRef 2) (utxoRef 3)
    result (Just $ countPolicy 1) candidate{Policy.previous = previous, Policy.transactions = [merge]} `shouldBe` Right ()

  it "rejects an invalid intermediate UTxO even if a later transaction would repair it" $ do
    let split = SimpleTx 9 (utxoRef 1) (utxoRef 2 <> utxoRef 3)
        merge = SimpleTx 10 (utxoRef 2 <> utxoRef 3) (utxoRef 4)
    result (Just $ countPolicy 1) candidate{Policy.transactions = [split, merge]}
      `shouldBe` Left (Just split, MaxUTxOCountExceeded 2 1)

  it "reports the first ordinary transaction forbidden by policy" $
    result (Just denyTransactions) candidate{Policy.transactions = [Scenario.transactionOne]}
      `shouldBe` Left (Just Scenario.transactionOne, violation)

  it "does not admit new outputs from an already-settled deposit twice" $ do
    let previous = Scenario.initialSnapshot{utxoToCommit = Just $ utxoRef 3, depositTxId = Just 7}
    result (Just $ countPolicy 2) candidate{Policy.previous = previous, Policy.version = 1} `shouldBe` Right ()
    result (Just $ countPolicy 1) candidate{Policy.previous = previous, Policy.version = 1}
      `shouldBe` Left (Nothing, MaxUTxOCountExceeded 2 1)

  describe "leader proposals" $ do
    it "reports policy rejection without recording or broadcasting the proposal" $ do
      let program = do
            request <- nextSnapshotRequest cardanoSnapshotLimits 0 Scenario.initialSnapshot (Seq.singleton Scenario.transactionOne) mempty Nothing NoDecommit Nothing
            traverse_ (Staging.sendSnapshot $ Coordinated.start open) request
      Interpreter.runProgram (config $ Just denyTransactions) program
        `shouldBe` Continue
          []
          [ ClientEffect
              ServerOutput.SnapshotRequestRejectedByPolicy
                { headId = testHeadId
                , snapshotNumber = 1
                , transactionId = Just 1
                , depositTxId = Nothing
                , policyViolation = violation
                }
          ]

    it "skips a disallowed deposit and proposes the next allowed candidate" $ do
      let validation = allowAll{validateDeposit = \depositId _ -> if depositId == 7 then Left violation else Right ()}
          pending = Map.fromList [(7, depositFixture (utxoRef 3)), (8, depositFixture (utxoRef 4))]
          outcome = Interpreter.runProgram (config $ Just validation) $ do
            request <- nextSnapshotRequest cardanoSnapshotLimits 0 Scenario.initialSnapshot mempty pending Nothing NoDecommit Nothing
            traverse_ (Staging.sendSnapshot $ Coordinated.start open) request
      outcome
        `shouldBe` Continue
          [SnapshotRequestDecided 1]
          [ ClientEffect $ ServerOutput.DepositRejectedByPolicy testHeadId 1 7 violation
          , NetworkEffect $ ReqSn 0 1 [] Nothing (Just 8)
          ]

    it "reports a deposit rejected by the candidate UTxO policy" $ do
      let pending = Map.singleton 7 $ depositFixture $ utxoRef 3
          outcome =
            Interpreter.runProgram (config $ Just $ countPolicy 1) $
              void $
                nextSnapshotRequest cardanoSnapshotLimits 0 Scenario.initialSnapshot mempty pending Nothing NoDecommit Nothing
      outcome `shouldBe` Continue [] [ClientEffect $ ServerOutput.DepositRejectedByPolicy testHeadId 1 7 (MaxUTxOCountExceeded 2 1)]
      let smallerHead = Scenario.initialSnapshot{utxo = mempty}
          retried =
            expectResult (config $ Just $ countPolicy 1) $
              nextSnapshotRequest cardanoSnapshotLimits 0 smallerHead mempty pending Nothing NoDecommit Nothing
      (retried >>= requestDepositTxId) `shouldBe` Just 7

    it "carries an authorised deposit even when new deposit admission is disabled" $ do
      let deposited = utxoRef 3
          previous = Scenario.initialSnapshot{utxoToCommit = Just deposited, depositTxId = Just 7}
          pending = Map.singleton 7 $ depositFixture deposited
          request =
            expectResult (config $ Just denyDeposits) $
              nextSnapshotRequest cardanoSnapshotLimits 0 previous mempty pending (Just 7) NoDecommit (Just $ ContinueCommit (7, depositFixture deposited))
      (request >>= requestDepositTxId) `shouldBe` Just 7

  it "round-trips snapshot policy failures with and without an offending transaction" $
    forM_ [Nothing, Just 1] $ \tx -> do
      let reason :: RequirementFailure SimpleTx
          reason = ReqSnPolicyViolation 1 tx violation
      decodeFull' (serialize' reason) `shouldBe` Right reason

  describe "follower signatures" $ do
    it "does not call the signer or stage changes after policy rejection" $ do
      let (_, traceSteps) =
            Interpreter.traceProgram (config $ Just denyTransactions) $
              Workflow.run $
                ReqSn.workflow args{ReqSn.transactionIds = [1]}
      traceSteps `shouldSatisfy` notElem (Trace.PrimitiveCalled "sign snapshot")
      traceSteps `shouldSatisfy` all (\case Trace.Changed{} -> False; Trace.Emitted{} -> False; _ -> True)

    it "rejects a registry transaction that bypassed ReqTx policy admission" $
      runFollower denyTransactions args{ReqSn.transactionIds = [1]}
        `shouldBe` Error (RequireFailed $ ReqSnPolicyViolation 1 (Just 1) violation)

    it "rejects a disallowed deposit before acknowledging it" $
      runFollower denyDeposits args{ReqSn.depositTxId = Just 7, ReqSn.pendingDeposits = Map.singleton 7 $ depositFixture $ utxoRef 3}
        `shouldBe` Error (RequireFailed $ ReqSnPolicyViolation 1 Nothing violation)

    it "checks UTxO policy even when the requested transaction list is empty" $
      runFollower (countPolicy 0) args
        `shouldBe` Error (RequireFailed $ ReqSnPolicyViolation 1 Nothing $ MaxUTxOCountExceeded 1 0)

    it "checks the decommit independently of prior ReqDec admission" $
      runFollower denyTransactions args{ReqSn.decommitTx = Just Scenario.transactionOne}
        `shouldBe` Error (RequireFailed $ ReqSnPolicyViolation 1 (Just 1) violation)

    it "acknowledges an allowed request" $
      runFollower allowAll args{ReqSn.transactionIds = [1]} `shouldSatisfy` acknowledged

    it "acknowledges a carried deposit under a policy forbidding new deposits" $ do
      let deposited = utxoRef 3
          previous = Scenario.initialSnapshot{utxoToCommit = Just deposited, depositTxId = Just 7}
          os = open{coordinatedHeadState = open.coordinatedHeadState{confirmedSnapshot = ConfirmedSnapshot previous mempty}}
      runFollower denyDeposits args{ReqSn.openState = os, ReqSn.depositTxId = Just 7, ReqSn.pendingDeposits = Map.singleton 7 $ depositFixture deposited}
        `shouldSatisfy` acknowledged

candidate :: Policy.Candidate SimpleTx
candidate = Policy.Candidate 0 Scenario.initialSnapshot [] Nothing Nothing

result :: Maybe (UserValidation SimpleTx) -> Policy.Candidate SimpleTx -> Either (Maybe SimpleTx, PolicyViolation) ()
result validation request = case expectResult (config validation) (Policy.validate request) of
  Left (Policy.Failure tx reason) -> Left (tx, reason)
  Right _ -> Right ()

config :: Maybe (UserValidation SimpleTx) -> Interpreter.InterpreterConfig SimpleTx
config validation = (testInterpreterConfig simpleLedger){Interpreter.userValidation = validation}

allowAll :: UserValidation SimpleTx
allowAll =
  UserValidation
    { validateTransaction = const $ Right ()
    , validateDeposit = \_ _ -> Right ()
    , utxoValidation = utxoValidationWith $ \_ _ -> Right ()
    }

denyDeposits, denyTransactions :: UserValidation SimpleTx
denyDeposits = allowAll{validateDeposit = \_ _ -> Left violation}
denyTransactions = allowAll{validateTransaction = const $ Left violation}

countPolicy :: Natural -> UserValidation SimpleTx
countPolicy maximumCount =
  allowAll
    { utxoValidation = utxoValidationWith $ \active _ ->
        let actualCount = fromIntegral $ length active
         in if actualCount > maximumCount then Left MaxUTxOCountExceeded{actualCount, maximumCount} else Right ()
    }

violation :: PolicyViolation
violation = PolicyMintingViolation mempty mempty

depositFixture :: UTxOType SimpleTx -> Deposit SimpleTx
depositFixture deposited = Deposit{headId = testHeadId, deposited, created = initialChainTime, deadline = addUTCTime 3600 initialChainTime, status = Active, depositSigners = mempty}

open :: OpenState SimpleTx
open =
  let os = Scenario.openState Scenario.initialNode
   in os{coordinatedHeadState = os.coordinatedHeadState{allTxs = Map.singleton 1 Scenario.transactionOne}}

args :: ReqSn.Args SimpleTx
args =
  ReqSn.Args
    { env = Configuration.ruleEnvironment $ Scenario.environment 0
    , pendingDeposits = mempty
    , chainPointTime = Scenario.initialNode.chainPointTime
    , openState = open
    , ttl = 2
    , sender = alice
    , snapshotVersion = 0
    , snapshotNumber = 1
    , transactionIds = []
    , decommitTx = Nothing
    , depositTxId = Nothing
    }

runFollower :: UserValidation SimpleTx -> ReqSn.Args SimpleTx -> Outcome SimpleTx
runFollower validation request = Interpreter.runProgram (config $ Just validation) $ Workflow.run $ ReqSn.workflow request

acknowledged :: Outcome SimpleTx -> Bool
acknowledged = \case
  Continue _ effects -> any (\case NetworkEffect AckSn{} -> True; _ -> False) effects
  _ -> False

-- Run the public input workflow as Bob, who leads the second snapshot.
runInput :: UserValidation SimpleTx -> NodeState SimpleTx -> Input SimpleTx -> Outcome SimpleTx
runInput validation node input =
  Interpreter.runProgram
    (Configuration.interpreterConfig (Scenario.environment 1) simpleLedger){Interpreter.userValidation = Just validation}
    $ Workflow.run
    $ Input.workflow
      Input.Args
        { env = Configuration.ruleEnvironment $ Scenario.environment 1
        , now = initialChainTime
        , nodeState = node
        , input = input
        }
