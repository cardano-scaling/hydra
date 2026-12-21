{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Hydra.HeadLogic.ProgramSpec (spec) where

import Hydra.HeadLogic.Policy (checkTransactionUTxO)
import Hydra.HeadLogic.Program (foldProgram, instruction, suspend)
import Hydra.Node.HeadLogic.Configuration qualified as Configuration
import Hydra.Prelude hiding (trace)
import Hydra.Prelude qualified as Prelude
import Test.Hydra.HeadLogic.Interpreter (evaluateResult, testInterpreterConfig)
import Test.Hydra.Prelude (
  Spec,
  describe,
  failure,
  it,
  shouldBe,
  shouldNotContain,
  shouldSatisfy,
 )

import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Hydra.Agda.OffChainReference (
  HsReqTxChange (..),
  HsReqTxEffect (..),
  HsReqTxOutcome (..),
  HsReqTxTerminal (..),
  reqTxOutcomeRef,
 )
import Hydra.Chain.ChainState (ChainSlot)
import Hydra.HeadLogic.Interpreter qualified as Interpreter
import Hydra.HeadLogic.Program qualified as Program
import Hydra.HeadLogic.Rules.Network.ReqTx qualified as ReqTx
import Hydra.HeadLogic.Trace qualified as Trace
import Hydra.HeadLogic.Workflow qualified as Workflow
import Hydra.HeadLogicSpec (inOpenState, testSnapshot, withAccumulators, zeroChainPointTime)
import Hydra.Ledger (Ledger (..), ValidationError (..))
import Hydra.Ledger.Simple (SimpleTx (..), simpleLedger)
import Hydra.Network.Message (Message (..))
import Hydra.Node.Environment (Environment (..))
import Hydra.Node.HeadLogic (
  CoordinatedHeadState (..),
  Effect (..),
  HeadState (..),
  OpenState (..),
  Outcome (..),
  SeenSnapshot (..),
  StateChanged (..),
  TTL,
  WaitReason (..),
  aggregateState,
  ruleEnvironment,
 )
import Hydra.Node.State (Deposit (..), DepositStatus (..), NodeState (..), initialChainTime)
import Hydra.Tx.IsTx (UTxOType, txId)
import Hydra.Tx.Party (Party)
import Hydra.Tx.Snapshot (ConfirmedSnapshot (..), Snapshot (..))
import Hydra.UserValidationRules (PolicyViolation (..), UserValidation (..))
import Test.Hydra.HeadLogic.Debugger qualified as Debug
import Test.Hydra.HeadLogic.State ()
import Test.Hydra.Ledger (utxoValidationWith)
import Test.Hydra.Ledger.Simple (aValidTx, utxoRef)
import Test.Hydra.Node.Fixture (testEnvironment)
import Test.Hydra.Node.State ()
import Test.Hydra.Tx.Fixture (alice, bob, carol, testHeadId)

spec :: Spec
spec = do
  reificationSpec
  capacityPruningSpec
  transactionUTxOPolicySpec
  describe "crem phases with program actions" $ specWith (Workflow.run . ReqTx.workflow)

transactionUTxOPolicySpec :: Spec
transactionUTxOPolicySpec = describe "transaction UTxO policy" $ do
  let coordinated = emptyOpenState.coordinatedHeadState
      configWithLimit :: Natural -> Interpreter.InterpreterConfig SimpleTx
      configWithLimit limit =
        let validation =
              (transactionPolicyWith $ const $ Right ())
                { utxoValidation = utxoValidationWith $ \active _ ->
                    let count = fromIntegral $ length active
                     in if count <= limit
                          then Right ()
                          else Left MaxUTxOCountExceeded{actualCount = count, maximumCount = limit}
                }
         in (testInterpreterConfig simpleLedger){Interpreter.userValidation = Just validation}

  it "allows the transaction when no policy is configured" $
    evaluateResult (testInterpreterConfig simpleLedger) (checkTransactionUTxO coordinated sampleTx)
      `shouldBe` Right (Right ())

  it "checks the output count after applying the transaction" $ do
    evaluateResult (configWithLimit 1) (checkTransactionUTxO coordinated sampleTx)
      `shouldBe` Right (Right ())
    evaluateResult (configWithLimit 0) (checkTransactionUTxO coordinated sampleTx)
      `shouldBe` Right (Left MaxUTxOCountExceeded{actualCount = 1, maximumCount = 0})

  it "allows a transaction that brings the UTxO back within the limit" $ do
    let overLimit = coordinated{localUTxO = utxoRef 42}
        spending = SimpleTx 43 (utxoRef 42) mempty
    evaluateResult (configWithLimit 0) (checkTransactionUTxO overLimit spending)
      `shouldBe` Right (Right ())

reificationSpec :: Spec
reificationSpec =
  it "reifies suspension without evaluating its unreachable continuation" $ do
    let program :: Program.Program SimpleTx ()
        program = do
          _ <- suspend waitReason
          Prelude.error "reification evaluates the suspended continuation"
    case Debug.cursor program of
      Debug.Await (Program.Suspend actualReason) _ -> actualReason `shouldBe` waitReason
      _ -> failure "expected a suspended instruction" :: IO ()

capacityPruningSpec :: Spec
capacityPruningSpec = it "requests a pruning round when a settling deposit blocks the first transaction" $ do
  let deposited = utxoRef 99
      pending = Map.singleton 7 $ depositFixture Active deposited
      st =
        emptyOpenState
          { coordinatedHeadState =
              emptyOpenState.coordinatedHeadState
                { confirmedSnapshot = settlingSnapshot deposited
                , localUTxO = deposited
                , localTxs = Seq.singleton $ aValidTx 99
                , currentDepositTxId = Just 7
                }
          }
      program =
        Workflow.run $
          ReqTx.workflow
            ReqTx.Args
              { env = ruleEnvironment testEnvironment
              , chainPointTime = zeroChainPointTime
              , openState = st
              , ttl = 1
              , pendingDeposits = pending
              , transaction = sampleTx
              }
      outcome = Interpreter.runProgram (testInterpreterConfig simpleLedger) program
  outcome `shouldBe` Continue [received, applied, SnapshotRequestDecided 1] [NetworkEffect $ ReqSn 0 1 [] Nothing (Just 7)]

type ReqTxRule = ReqTx.Args SimpleTx -> Program.Program SimpleTx ()

specWith :: ReqTxRule -> Spec
specWith runReqTx = do
  describe "ReqTx program" $ do
    it "agrees with the production wrapper" $ do
      let program = reqTxProgram alice 1 emptyOpenState sampleTx
      Interpreter.runProgram
        (Configuration.interpreterConfig testEnvironment simpleLedger)
        ( Workflow.run $
            ReqTx.workflow
              ReqTx.Args
                { env = Configuration.ruleEnvironment testEnvironment
                , chainPointTime = zeroChainPointTime
                , openState = emptyOpenState
                , ttl = 1
                , pendingDeposits = mempty
                , transaction = sampleTx
                }
        )
        `shouldBe` Interpreter.runProgram (testInterpreterConfig simpleLedger) program

    it "a follower applies the transaction without requesting a snapshot" $ do
      Interpreter.runProgram (testInterpreterConfig simpleLedger) (reqTxProgram bob 1 emptyOpenState sampleTx)
        `shouldBe` Continue [received, applied] []

    it "rejects a transaction forbidden by policy while retries remain" $ do
      let violation = MaxOutputDatumSizeExceeded{actualDatumSize = 2, maximumDatumSize = 1}
          ledger :: Ledger SimpleTx
          ledger = Ledger $ \_ _ _ -> Prelude.error "policy rejection reaches the ledger"
          validation = transactionPolicyWith $ \tx ->
            if tx == sampleTx
              then Left violation
              else Prelude.error "policy receives a different transaction"
          config = (testInterpreterConfig ledger){Interpreter.userValidation = Just validation}
      Interpreter.runProgram config (reqTxProgram bob 1 emptyOpenState sampleTx)
        `shouldBe` Continue
          [ TxInvalid
              { headId = testHeadId
              , utxo = mempty
              , transaction = sampleTx
              , validationError = PolicyValidationError violation
              }
          ]
          []

    it "applies a transaction allowed by the configured policy" $ do
      let validation = transactionPolicyWith $ const $ Right ()
          config = (testInterpreterConfig simpleLedger){Interpreter.userValidation = Just validation}
      Interpreter.runProgram config (reqTxProgram bob 1 emptyOpenState sampleTx)
        `shouldBe` Continue [received, applied] []

    it "a leader records the request before broadcasting its transaction IDs" $ do
      Interpreter.runProgram (testInterpreterConfig simpleLedger) (reqTxProgram alice 1 emptyOpenState sampleTx)
        `shouldBe` Continue
          [received, applied, SnapshotRequestDecided 1]
          [NetworkEffect $ ReqSn 0 1 [txId sampleTx] Nothing Nothing]

    it "a controlled ledger failure retains the transaction while waiting" $ do
      let outcome = Interpreter.runProgram (testInterpreterConfig rejectingLedger) (reqTxProgram alice 1 emptyOpenState sampleTx)
      outcome `shouldBe` Wait (WaitOnNotApplicableTx ledgerFailure) [received]
      case (aggregateState (inOpenState testParties) outcome).headState of
        Open st -> st.coordinatedHeadState.allTxs `shouldBe` Map.singleton (txId sampleTx) sampleTx
        other -> failure $ "expected an open head, got " <> show other

    it "an exhausted request records invalidation and finishes normally" $ do
      Interpreter.runProgram (testInterpreterConfig rejectingLedger) (reqTxProgram alice 0 emptyOpenState sampleTx)
        `shouldBe` Continue
          [received, TxInvalid{headId = testHeadId, utxo = mempty, transaction = sampleTx, validationError = ledgerFailure}]
          []

    it "the ledger instruction can be intercepted without replacing the rule" $ do
      let program = foldProgram rejectLedgerQuery (reqTxProgram alice 1 emptyOpenState sampleTx)
          ledger :: Ledger SimpleTx
          ledger = Ledger $ \_ _ _ -> Prelude.error "intercepted query reaches the real ledger"
      Interpreter.runProgram (testInterpreterConfig ledger) program
        `shouldBe` Wait (WaitOnNotApplicableTx ledgerFailure) [received]

    it "queries the ledger once on both acceptance and ledger rejection" $ do
      forM_ [simpleLedger, rejectingLedger] $ \ledger -> do
        let (_, trace) = Interpreter.traceProgram (testInterpreterConfig ledger) (reqTxProgram alice 1 emptyOpenState sampleTx)
        length [() | Trace.LedgerApplied _ <- trace] `shouldBe` 1

    it "rejects an output collision before querying the ledger" $ do
      let st = emptyOpenState{coordinatedHeadState = emptyOpenState.coordinatedHeadState{localUTxO = utxoRef 42}}
          ledger :: Ledger SimpleTx
          ledger = Ledger $ \_ _ _ -> Prelude.error "output collision reaches the ledger"
      Interpreter.runProgram (testInterpreterConfig ledger) (reqTxProgram bob 1 st sampleTx)
        `shouldBe` Wait
          (WaitOnNotApplicableTx $ ValidationError "transaction creates an output the head already holds")
          [received]

    it "reports ledger failure before testing a pending deposit collision" $ do
      let pending = Map.singleton 7 $ depositFixture Active (utxoRef 42)
          program =
            runReqTx
              ReqTx.Args
                { env = ruleEnvironment testEnvironment
                , chainPointTime = zeroChainPointTime
                , openState = emptyOpenState
                , ttl = 1
                , pendingDeposits = pending
                , transaction = sampleTx
                }
          (outcome, trace) = Interpreter.traceProgram (testInterpreterConfig rejectingLedger) program
      outcome `shouldBe` Wait (WaitOnNotApplicableTx ledgerFailure) [received]
      trace `shouldNotContain` [Trace.BooleanTraced "outputs do not collide with pending deposits" False]

    it "tracing preserves successful, suspended, and timed-out outcomes" $ do
      forM_ [simpleLedger, rejectingLedger] $ \ledger ->
        forM_ [0, 1] $ \ttl -> do
          let program = reqTxProgram alice ttl emptyOpenState sampleTx
              (outcome, trace) = Interpreter.traceProgram (testInterpreterConfig ledger) program
          outcome `shouldBe` Interpreter.runProgram (testInterpreterConfig ledger) program
          trace `shouldSatisfy` (not . null)

    it "reifying and lowering the actual rule preserves its outcome and trace" $ do
      forM_ [simpleLedger, rejectingLedger] $ \ledger ->
        forM_ [alice, bob] $ \actor ->
          forM_ [0, 1] $ \ttl -> do
            let program = reqTxProgram actor ttl emptyOpenState sampleTx
                restored = lowerProgram $ Debug.cursor program
            Interpreter.traceProgram (testInterpreterConfig ledger) restored `shouldBe` Interpreter.traceProgram (testInterpreterConfig ledger) program

    it "resumes the same reified ledger continuation with either reply" $ do
      let program = reqTxProgram alice 1 emptyOpenState sampleTx
          ledger :: Ledger SimpleTx
          ledger = Ledger $ \_ _ _ -> Prelude.error "resumed continuation queries the ledger again"
      case pauseAtLedger 6 $ Debug.cursor program of
        Nothing -> failure "ReqTx does not expose its ledger query within five instructions"
        Just (LedgerPause slot utxo tx resume) -> do
          slot `shouldBe` 0
          utxo `shouldBe` mempty
          tx `shouldBe` sampleTx
          Interpreter.runProgram (testInterpreterConfig ledger) (lowerProgram $ resume $ Right $ utxoRef 42)
            `shouldBe` Continue
              [applied, SnapshotRequestDecided 1]
              [NetworkEffect $ ReqSn 0 1 [txId sampleTx] Nothing Nothing]
          Interpreter.runProgram (testInterpreterConfig ledger) (lowerProgram $ resume $ Left ledgerFailure)
            `shouldBe` Wait (WaitOnNotApplicableTx ledgerFailure) []

    it "handles deposit collisions across status, settlement, and retry budget" $
      forM_ [Inactive, Active, Expired] $ \status ->
        forM_ [False, True] $ \settling ->
          forM_ [False, True] $ \colliding ->
            forM_ [0, 1] $ \ttl -> do
              let deposited = utxoRef $ if colliding then 42 else 99
                  deposit = depositFixture status deposited
                  pending = Map.singleton 7 deposit
                  confirmed
                    | settling = settlingSnapshot deposited
                    | otherwise = InitialSnapshot testHeadId
                  st = emptyOpenState{coordinatedHeadState = emptyOpenState.coordinatedHeadState{confirmedSnapshot = confirmed}}
                  program =
                    runReqTx
                      ReqTx.Args
                        { env = ruleEnvironment testEnvironment
                        , chainPointTime = zeroChainPointTime
                        , openState = st
                        , ttl = ttl
                        , pendingDeposits = pending
                        , transaction = sampleTx
                        }
                  outcome = Interpreter.runProgram (testInterpreterConfig simpleLedger) program
                  err = ValidationError "transaction creates an output a pending deposit names"
              if colliding && (status /= Expired || settling)
                then
                  outcome
                    `shouldBe` if ttl > 0
                      then Wait (WaitOnNotApplicableTx err) [received]
                      else Continue [received, TxInvalid{headId = testHeadId, utxo = mempty, transaction = sampleTx, validationError = err}] []
                else case outcome of
                  Continue{stateChanges} -> take 2 stateChanges `shouldBe` [received, applied]
                  other -> failure $ "expected transaction application, got " <> show other

    it "carries an existing decommit in the next request" $ do
      let decommit = aValidTx 99
          st = emptyOpenState{coordinatedHeadState = emptyOpenState.coordinatedHeadState{decommitTx = Just decommit}}
          outcome = Interpreter.runProgram (testInterpreterConfig simpleLedger) $ reqTxProgram alice 1 st sampleTx
      outcome
        `shouldBe` Continue
          [received, applied, SnapshotRequestDecided 1]
          [NetworkEffect $ ReqSn 0 1 [txId sampleTx] (Just decommit) Nothing]

  describe "ReqTx Agda agreement" $
    it "compares terminal outcome and ordered change/effect tags over the bounded model" $
      forM_ [False, True] $ \applicable ->
        forM_ [0, 1] $ \ttl ->
          forM_ [False, True] $ \inFlight ->
            forM_ (zip [0 ..] testParties) $ \(partyIndex, actor) ->
              forM_ [1 .. 6] $ \nextNumber -> do
                let previousNumber = fromInteger (nextNumber - 1)
                    confirmed
                      | previousNumber == 0 = InitialSnapshot testHeadId
                      | otherwise = ConfirmedSnapshot (testSnapshot previousNumber 0 [] mempty) mempty
                    seen
                      | inFlight = RequestedSnapshot previousNumber (fromInteger nextNumber)
                      | otherwise = LastSeenSnapshot previousNumber
                    st =
                      emptyOpenState
                        { coordinatedHeadState =
                            emptyOpenState.coordinatedHeadState
                              { confirmedSnapshot = confirmed
                              , seenSnapshot = seen
                              }
                        }
                    ledger = if applicable then simpleLedger else rejectingLedger
                    outcome = Interpreter.runProgram (testInterpreterConfig ledger) (reqTxProgram actor (fromInteger ttl) st sampleTx)
                    expected = reqTxOutcomeRef applicable ttl inFlight 2 nextNumber partyIndex
                projectReqTxOutcome outcome `shouldBe` Right expected
 where
  reqTxProgram :: Party -> TTL -> OpenState SimpleTx -> SimpleTx -> Program.Program SimpleTx ()
  reqTxProgram actor ttl st transaction =
    runReqTx
      ReqTx.Args
        { env = ruleEnvironment testEnvironment{party = actor}
        , chainPointTime = zeroChainPointTime
        , openState = st
        , ttl = ttl
        , pendingDeposits = mempty
        , transaction = transaction
        }

testParties :: [Party]
testParties = [alice, bob, carol]

emptyOpenState :: OpenState SimpleTx
emptyOpenState = case (inOpenState testParties).headState of
  Open st -> st
  _ -> Prelude.error "inOpenState does not construct an open head"

sampleTx :: SimpleTx
sampleTx = aValidTx 42

received, applied :: StateChanged SimpleTx
received = TransactionReceived sampleTx
applied = TransactionAppliedToLocalUTxO testHeadId sampleTx

ledgerFailure :: ValidationError
ledgerFailure = ValidationError "controlled ledger rejection"

transactionPolicyWith :: (SimpleTx -> Either PolicyViolation ()) -> UserValidation SimpleTx
transactionPolicyWith check =
  UserValidation
    { validateTransaction = check
    , validateDeposit = \_ _ -> Right ()
    , utxoValidation = utxoValidationWith $ \_ _ -> Right ()
    }

rejectingLedger :: Ledger SimpleTx
rejectingLedger = Ledger $ \_ _ txs -> case txs of
  [tx] -> Left (tx, ledgerFailure)
  _ -> Prelude.error "ReqTx sends more than one transaction to the ledger"

depositFixture :: DepositStatus -> UTxOType SimpleTx -> Deposit SimpleTx
depositFixture status deposited =
  Deposit{headId = testHeadId, deposited, created = initialChainTime, deadline = addUTCTime 3600 initialChainTime, status, depositSigners = mempty}

settlingSnapshot :: UTxOType SimpleTx -> ConfirmedSnapshot SimpleTx
settlingSnapshot deposited =
  ConfirmedSnapshot
    (withAccumulators $ (testSnapshot 0 0 [] mempty){utxoToCommit = Just deposited, depositTxId = Just 7})
    mempty

rejectLedgerQuery :: Program.Instruction SimpleTx a -> Program.Program SimpleTx a
rejectLedgerQuery = \case
  Program.ApplyTransaction{} -> pure $ Left ledgerFailure
  op -> instruction op

-- | Preserve every modeled tag and fail on unsupported output, rather than
-- treating unmodeled rejection or effects as successful nonacceptance.
projectReqTxOutcome :: Outcome SimpleTx -> Either String HsReqTxOutcome
projectReqTxOutcome = \case
  Continue{stateChanges, effects} ->
    HsReqTxOutcome ReqTxFinished <$> traverse projectChange stateChanges <*> traverse projectEffect effects
  Wait{reason = WaitOnNotApplicableTx err, stateChanges}
    | err == ledgerFailure ->
        HsReqTxOutcome ReqTxWaiting <$> traverse projectChange stateChanges <*> pure []
  other -> Left $ "unmodeled outcome: " <> show other
 where
  projectChange :: StateChanged SimpleTx -> Either String HsReqTxChange
  projectChange = \case
    TransactionReceived{} -> Right ReqTxReceived
    TransactionAppliedToLocalUTxO{} -> Right ReqTxApplied
    TxInvalid{} -> Right ReqTxInvalid
    SnapshotRequestDecided{} -> Right ReqTxSnapshotDecided
    other -> Left $ "unmodeled change: " <> show other
  projectEffect :: Effect SimpleTx -> Either String HsReqTxEffect
  projectEffect = \case
    NetworkEffect ReqSn{} -> Right ReqTxRequestSnapshot
    other -> Left $ "unmodeled effect: " <> show other

lowerProgram :: Debug.Cursor tx a -> Program.Program tx a
lowerProgram = \case
  Debug.Done result -> pure result
  Debug.Await op resume -> instruction op >>= lowerProgram . resume

data LedgerPause tx
  = LedgerPause
      ChainSlot
      (UTxOType tx)
      tx
      (Either ValidationError (UTxOType tx) -> Debug.Cursor tx ())

-- | Step through the bounded prefix without evaluating the ledger query.
pauseAtLedger :: Int -> Debug.Cursor tx () -> Maybe (LedgerPause tx)
pauseAtLedger fuel view
  | fuel <= 0 = Nothing
  | otherwise = case view of
      Debug.Await op resume -> case op of
        Program.ApplyTransaction slot utxo tx -> Just $ LedgerPause slot utxo tx resume
        Program.GetUserValidation -> pauseAtLedger (fuel - 1) (resume Nothing)
        Program.Change{} -> pauseAtLedger (fuel - 1) (resume ())
        Program.TraceBoolean _ answer -> pauseAtLedger (fuel - 1) (resume answer)
        _ -> Nothing
      Debug.Done{} -> Nothing

waitReason :: WaitReason SimpleTx
waitReason = WaitOnSnapshotNumber 1
