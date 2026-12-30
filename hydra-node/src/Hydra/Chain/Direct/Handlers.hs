{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Provide infrastructure-independent "handlers" for posting transactions and following the chain.
--
-- This module encapsulates the transformation logic between cardano transactions and `HydraNode` abstractions
-- `PostChainTx` and `OnChainTx`, and maintenance of on-chain relevant state.
module Hydra.Chain.Direct.Handlers where

import Hydra.Prelude

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api (ppMaxValSizeL)
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes (ProtVer (..))
import Cardano.Ledger.Binary (serialize)
import Cardano.Ledger.Core (PParams, ppMaxTxSizeL, ppProtocolVersionL)
import Cardano.Slotting.Slot (SlotNo (..))
import Control.Concurrent.Class.MonadSTM (modifyTVar, readTVarIO, writeTVar)
import Control.Exception (ErrorCall (ErrorCallWithLocation))
import Control.Lens ((^.))
import Control.Monad.Class.MonadSTM (throwSTM)
import Control.Tracer.JSON (Tracer, traceWith)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict qualified as Map
import Hydra.Cardano.Api (
  Address,
  BlockHeader,
  ByronAddr,
  ChainPoint (..),
  LedgerEra,
  NetworkId,
  Tx,
  TxId,
  TxIn,
  TxOut,
  UTxO,
  Value,
  calculateMinimumUTxO,
  chainPointToSlotNo,
  findTxOutByAddress,
  fromCtxUTxOTxOut,
  getChainPoint,
  liftEither,
  selectLovelace,
  serialiseToCBOR,
  shelleyBasedEra,
  throwError,
  toCtxUTxOTxOut,
  toLedgerValue,
  toShelleyNetwork,
  txOutAddress,
  txOutValue,
  txOuts',
  pattern ByronAddressInEra,
  pattern TxIn,
 )
import Hydra.Cardano.Api qualified as Cardano
import Hydra.Chain (
  Chain (..),
  ChainCallback,
  ChainEvent (..),
  ChainStateHistory,
  OnChainTx (..),
  PostChainTx (..),
  PostTxError (..),
  currentState,
  pushNewState,
  rollbackHistory,
 )
import Hydra.Chain.Backend (L1Parameters (..))
import Hydra.Chain.ChainState (
  ChainSlot,
  ChainStateType,
  IsChainState,
 )
import Hydra.Chain.Direct.State (
  ChainContext (..),
  ChainStateAt (..),
  ContestTxError (..),
  IncrementTxError (..),
  PartialFanoutError (..),
  PartialFanoutPlan (..),
  chainSlotFromPoint,
  close,
  closedThreadOutputOf,
  contestWithOutput,
  decrement,
  dryRunIncrementTx,
  fanout,
  finalPartialFanout,
  getKnownUTxO,
  partialFanoutFromPlan,
  prepareIncrement,
  preparePartialFanout,
  recover,
 )
import Hydra.Chain.Direct.TimeHandle (TimeHandle (..))
import Hydra.Chain.Direct.Wallet (
  ErrCoverFee (..),
  TinyWallet (..),
  TinyWalletLog,
 )
import Hydra.Contract.Head qualified as Head
import Hydra.Ledger.Cardano (asConwayDeposit, asConwayTx, asDijkstraTx, compatibleUTxO, fromChainSlot, l1TxId, replaceOutputs, upgradeDraft, upgradeOutput)
import Hydra.Ledger.Cardano.Evaluate (EvaluationError (..), EvaluationReport, renderEvaluationReport)
import Hydra.Plutus.Extras.Time (posixToUTCTime)
import Hydra.Tx (
  CommitBlueprintTx (..),
  ConfirmedSnapshot,
  HeadId,
  HeadParameters (..),
  IsTx (..),
  UTxOType,
  headIdToPolicyId,
  headSeedToTxIn,
 )
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.Contest (ClosedThreadOutput (..))
import Hydra.Tx.ContestationPeriod (toNominalDiffTime)
import Hydra.Tx.Deposit (DepositDeadline (..), DepositObservation (..), decodeDepositDatum, depositAddress, depositTx, observeDepositTx)
import Hydra.Tx.DepositPeriod (DepositPeriod)
import Hydra.Tx.DepositPeriod qualified as DepositPeriod
import Hydra.Tx.Init (initTx)
import Hydra.Tx.IsTx (combinedUTxO)
import Hydra.Tx.Observe (
  CloseObservation (..),
  ContestObservation (..),
  DecrementObservation (..),
  FanoutObservation (..),
  HeadObservation (..),
  IncrementObservation (..),
  InitObservation (..),
  NotAnInitReason,
  PartialFanoutObservation (..),
  observeHeadTxWithReason,
 )
import Hydra.Tx.Recover (RecoverObservation (..))
import Hydra.Tx.Utils (findStateToken)
import System.IO.Error (userError)

-- | Only a transaction spending this batch's continuing head output can
-- reuse its size. Keep neither the transaction nor its UTxO alive.
data FanoutBatch tx = FanoutBatch !(TxIdType tx) !Int

-- | Handle of a mutable local chain state that is kept in the direct chain layer.
data LocalChainState m tx = LocalChainState
  { getLatest :: STM m (ChainStateType tx)
  , pushNew :: ChainStateType tx -> STM m ()
  , rollback :: ChainSlot -> STM m (ChainStateType tx)
  , history :: STM m (ChainStateHistory tx)
  , lastFanoutBatch :: TVar m (Maybe (FanoutBatch tx))
  }

-- | Initialize a new local chain state from a given chain state history.
newLocalChainState ::
  forall m tx.
  (IsChainState tx, MonadLabelledSTM m) =>
  ChainStateHistory tx ->
  m (LocalChainState m tx)
newLocalChainState chainState = do
  tv <- newLabelledTVarIO "local-chain-state" chainState
  lastFanoutBatch <- newLabelledTVarIO "last-fanout-batch" Nothing
  pure
    LocalChainState
      { getLatest = getLatest tv
      , pushNew = pushNew tv
      , rollback = rollback tv
      , history = readTVar tv
      , lastFanoutBatch
      }
 where
  -- REVIEW: why using `currentState` instead of `lastKnown` ???
  getLatest :: TVar m (ChainStateHistory tx) -> STM m (ChainStateType tx)
  getLatest tv = currentState <$> readTVar tv

  pushNew :: TVar m (ChainStateHistory tx) -> ChainStateType tx -> STM m ()
  pushNew tv cs =
    modifyTVar tv (pushNewState cs)

  rollback :: TVar m (ChainStateHistory tx) -> ChainSlot -> STM m (ChainStateType tx)
  rollback tv chainSlot = do
    rolledBack <-
      readTVar tv
        <&> rollbackHistory chainSlot
    writeTVar tv rolledBack
    pure (currentState rolledBack)

-- * Posting Transactions

-- | A callback used to actually submit a transaction to the chain.
type SubmitTx m = Tx -> m ()

-- | Only the L1 transaction crosses this boundary. The Head stays on Conway.
data L1Tx
  = ConwayTx Tx
  | DijkstraTx (Api.Tx Api.DijkstraEra)

submissionId :: L1Tx -> TxId
submissionId = \case
  ConwayTx tx -> l1TxId tx
  DijkstraTx tx -> l1TxId tx

-- | A node-built transaction can be rebuilt if its parameters changed before
-- submission or the node explicitly rejected its era. A lost reply is never
-- enough to retry.
data SubmissionResult
  = Accepted
  | RebuildRequired (PostTxError Tx)
  | Rejected (PostTxError Tx)
  deriving stock (Eq)

-- | User-signed transactions can be forwarded once, never rebuilt.
submitSigned ::
  MonadThrow m =>
  Api.AnyCardanoEra ->
  (L1Tx -> m SubmissionResult) ->
  SubmitTx m
submitSigned era submit signed = do
  let reject reason = throwIO $ FailedToPostTx reason signed
  prepared <- case era of
    Api.AnyCardanoEra Api.ConwayEra -> pure $ ConwayTx signed
    Api.AnyCardanoEra Api.DijkstraEra ->
      either reject (pure . DijkstraTx) $ asDijkstraTx signed
    other -> reject $ "Unsupported L1 era: " <> show other
  submit prepared >>= requireAccepted

requireAccepted :: MonadThrow m => SubmissionResult -> m ()
requireAccepted = \case
  Accepted -> pure ()
  RebuildRequired err -> throwIO err
  Rejected err -> throwIO err

-- | Use the actual L1 ID if the submitted transaction cannot be represented
-- by the API. The ID of its original unsigned template can be different.
submissionError :: L1Tx -> Text -> PostTxError Tx
submissionError tx reason = case tx of
  ConwayTx signed -> FailedToPostTx reason signed
  DijkstraTx signed -> case asConwayTx signed of
    Right compatible -> FailedToPostTx reason compatible
    Left _ -> FailedToPostL1Tx reason (submissionId tx)

upgradeUTxO :: UTxO -> Api.UTxO Api.DijkstraEra
upgradeUTxO = UTxO.UTxO . Map.map upgradeOutput . UTxO.unUTxO

-- | User-signed transactions can only be forwarded. The node can rebuild
-- its own transactions when the backend reports an era mismatch.
data Submission m = Submission
  { submitUserTx :: SubmitTx m
  , submitNodeTx :: L1Tx -> m SubmissionResult
  }

-- | Blockfrost and the simulation submit Conway transactions.
conwaySubmission :: Monad m => SubmitTx m -> Submission m
conwaySubmission submit =
  Submission
    { submitUserTx = submit
    , submitNodeTx = \case
        ConwayTx tx -> Accepted <$ submit tx
        DijkstraTx{} -> pure $ Rejected $ UnexpectedPostTxError "Backend requires Conway"
    }

-- | A way to acquire a 'TimeHandle'
type GetTimeHandle m = m TimeHandle

mkChain ::
  (MonadSTM m, MonadThrow (STM m), MonadCatch m) =>
  Tracer m CardanoChainLog ->
  -- | Means to acquire a new 'TimeHandle'.
  GetTimeHandle m ->
  TinyWallet m ->
  ChainContext ->
  -- | Configured deposit period, bounding the validity of deposit txs.
  DepositPeriod ->
  LocalChainState m Tx ->
  Submission m ->
  Chain Tx m
mkChain tracer queryTimeHandle wallet ctx depositPeriod LocalChainState{getLatest, lastFanoutBatch} Submission{submitUserTx, submitNodeTx} =
  Chain
    { postTx = \tx -> do
        -- Assertions in the ledger libraries (calls to 'error', e.g. on a
        -- negative value) would otherwise bring down the node. Report them as
        -- a failure to post, with their own tag so they are not mistaken for
        -- a chain rejection.
        postWithOneRetry tx `catch` \(ErrorCallWithLocation reason location) ->
          throwIO (UnexpectedPostTxError{failureReason = toText $ reason <> "\n" <> location} :: PostTxError Tx)
    , draftDepositTx = \headId pparams currentSnapshot commitBlueprintTx deadline@(DepositDeadline deadlineTime) changeAddress -> do
        let CommitBlueprintTx{lookupUTxO, blueprintTx} = commitBlueprintTx
        ChainStateAt{spendableUTxO} <- atomically getLatest
        TimeHandle{currentPointInTime} <- queryTimeHandle
        -- XXX: What an error handling mess
        runExceptT $
          do
            liftEither $ do
              when (length (txOuts' blueprintTx) > fromIntegral (maxBound @Word16) + 1) $
                Left FailedToConstructDepositTx{failureReason = "Too many outputs in deposit blueprint"}
              rejectByronAddresses lookupUTxO
              rejectLowDeposits pparams lookupUTxO
            (currentSlot, currentTime) <- case currentPointInTime of
              Left failureReason -> throwError FailedToConstructDepositTx{failureReason}
              Right (s, t) -> pure (s, t)
            -- NOTE: A deposit only activates at @created + depositActivation@,
            -- with @created@ the upper validity bound set here, and expires at
            -- @deadline - depositPeriod@. Capping the grace time at half the
            -- deposit period keeps at least the other half as active window;
            -- the deadline term guards against deadlines closer than the
            -- @depositActivation + 2 * depositPeriod@ the API server uses.
            let untilDeadline = diffUTCTime deadlineTime currentTime
            let graceTime = min maxGraceTime $ min (untilDeadline / 2) (DepositPeriod.toNominalDiffTime depositPeriod / 2)
            -- NOTE: But also not make it smaller than 10 slots.
            let validBeforeSlot = currentSlot + fromInteger (truncate graceTime `max` 10)
            policyId <- maybe (throwError InvalidHeadId{headId}) pure (headIdToPolicyId headId)
            depositDraftTx <-
              liftEither $
                first (\input -> FailedToConstructDepositTx{failureReason = "Unsupported output in deposit: " <> show input}) $
                  depositTx (networkId ctx) pparams policyId commitBlueprintTx validBeforeSlot deadline changeAddress
            l1PParams <- lift $ getPParams wallet
            liftEither $ case l1PParams of
              ConwayParameters pp -> rejectOversizedDeposit pp ctx spendableUTxO headId currentSnapshot depositDraftTx validBeforeSlot
              DijkstraParameters pp -> rejectOversizedDeposit pp ctx spendableUTxO headId currentSnapshot depositDraftTx validBeforeSlot
            let inputs = getKnownUTxO ctx <> spendableUTxO <> lookupUTxO
            balanced <- balanceDraft wallet inputs l1PParams depositDraftTx FailedToConstructDepositTx
            current <- lift $ getPParams wallet
            when (current /= l1PParams) $
              throwError $
                FailedToConstructDepositTx "L1 parameters changed. Please draft the deposit again."
            draft <- liftEither $ case balanced of
              ConwayTx tx -> pure tx
              DijkstraTx tx -> first FailedToConstructDepositTx $ asConwayDeposit depositDraftTx tx
            let finalizedTx = sign wallet draft
            liftEither $ rejectUnobservableDeposit (networkId ctx) finalizedTx
            pure finalizedTx
    , submitTx = submitUserTx
    }
 where
  postWithOneRetry tx =
    postOnce tx >>= \case
      RebuildRequired _ -> postOnce tx >>= requireAccepted
      Accepted -> pure ()
      Rejected err -> throwIO err

  submitIfCurrent params signed = do
    current <- getPParams wallet
    if current == params
      then submitNodeTx signed
      else pure $ RebuildRequired $ submissionError signed "L1 parameters changed before submission"

  postOnce tx = do
    ChainStateAt{spendableUTxO} <- atomically getLatest
    traceWith tracer $ ToPost{toPost = tx}
    timeHandle <- queryTimeHandle
    let TimeHandle{slotFromUTCTime} = timeHandle
        inputs = getKnownUTxO ctx <> spendableUTxO
        finalize = finalizeTxWith wallet inputs

        -- Init needs the active era's parameters to calculate minimum ADA.
        finalizeInit params seedInput participants headParameters = case params of
          ConwayParameters pp ->
            finalize params $ initTx (networkId ctx) pp seedInput participants headParameters
          DijkstraParameters pp -> do
            let draft = initTx (networkId ctx) pp seedInput participants headParameters
            signBalanced wallet $ balanceDijkstra wallet inputs pp draft Nothing

        submitFanout seedTxIn source outputs deadlineSlot = do
          previous <- readTVarIO lastFanoutBatch
          (pparams, count, candidate) <- findFittingFanoutTx tracer wallet ctx spendableUTxO seedTxIn previous source outputs deadlineSlot
          signed <- finalize pparams candidate
          result <- submitIfCurrent pparams signed
          when (result == Accepted) $ do
            -- Finishing a selection must not constrain a later user request.
            let next
                  | count < UTxO.size outputs = Just $! FanoutBatch (submissionId signed) count
                  | otherwise = Nothing
            atomically $ writeTVar lastFanoutBatch $! next
          pure result

        resolveHeadInfo headSeed deadline = do
          slot <-
            either
              (\err -> throwIO (ContestationDeadlineOutsideTimeHorizon{failureReason = err} :: PostTxError Tx))
              pure
              (slotFromUTCTime deadline)
          tin <- maybe (throwIO (InvalidSeed{headSeed} :: PostTxError Tx)) pure (headSeedToTxIn headSeed)
          pure (slot, tin)
    case tx of
      FanoutTx{utxo, utxoToCommit, utxoToDecommit, headSeed, contestationDeadline} -> do
        (deadlineSlot, seedTxIn) <- resolveHeadInfo headSeed contestationDeadline
        -- 'combinedUTxO' is the set 'Hydra.Tx.Fanout.fanoutTx' counts in its
        -- redeemer and proves membership for, so its size is the exact gate
        -- on whether that transaction is worth building. It is also the set
        -- the closed datum commits to, so it doubles as the proof base of the
        -- partial fallback.
        let fullUTxO = combinedUTxO utxo utxoToCommit utxoToDecommit
            preferred
              | canBeVerifiedOnChain (UTxO.size fullUTxO) =
                  rightToMaybe $ fanout ctx spendableUTxO seedTxIn utxo utxoToCommit utxoToDecommit deadlineSlot
              | otherwise = Nothing
        submitFanout seedTxIn (RemainingUTxO preferred) fullUTxO deadlineSlot
      FinalPartialFanoutTx{utxoToDistribute, headSeed, contestationDeadline} -> do
        (deadlineSlot, seedTxIn) <- resolveHeadInfo headSeed contestationDeadline
        let preferred
              | canBeVerifiedOnChain (UTxO.size utxoToDistribute) =
                  rightToMaybe $ finalPartialFanout ctx spendableUTxO seedTxIn utxoToDistribute deadlineSlot
              | otherwise = Nothing
        submitFanout seedTxIn (RemainingUTxO preferred) utxoToDistribute deadlineSlot
      PartialFanoutTx{utxoToDistribute, utxoForProof, headSeed, contestationDeadline} -> do
        (deadlineSlot, seedTxIn) <- resolveHeadInfo headSeed contestationDeadline
        submitFanout seedTxIn SelectedUTxO{utxoForProof} utxoToDistribute deadlineSlot
      InitTx{participants, headParameters} -> do
        seedInput <-
          atomically $
            getSeedInput wallet >>= maybe (throwSTM (NoSeedInput @Tx)) pure
        params <- getPParams wallet
        signed <- finalizeInit params seedInput participants headParameters
        submitIfCurrent params signed
      _ -> do
        params <- getPParams wallet
        partial <- atomically (prepareTxToPost timeHandle ctx spendableUTxO tx)
        signed <- finalize params partial
        submitIfCurrent params signed

-- | Reject a drafted deposit the node would never observe on chain.
--
-- 'observeDepositTx' requires the deposit output's value to equal the value
-- recorded in its datum. Balancing tops every output up to its minimum ADA,
-- and the deposit output needs more than the deposited outputs themselves
-- because its inline datum embeds them. The datum keeps the original value,
-- so the finalized transaction would be ignored by every node, never reach
-- L2 and only be recoverable by hand. Report how much ADA is missing instead.
rejectUnobservableDeposit :: NetworkId -> Tx -> Either (PostTxError Tx) ()
rejectUnobservableDeposit networkId tx
  | isJust (observeDepositTx networkId tx) = Right ()
  | otherwise =
      case findTxOutByAddress (depositAddress networkId) tx of
        Just (_, depositOut)
          | Just (_, deposited, _) <- decodeDepositDatum (toShelleyNetwork networkId) (toCtxUTxOTxOut depositOut)
          , let providedValue = UTxO.totalLovelace deposited
          , let minimumValue = selectLovelace (txOutValue depositOut)
          , providedValue < minimumValue ->
              Left DepositTooLow{providedValue, minimumValue}
        _ -> Left FailedToConstructDepositTx{failureReason = "Drafted deposit transaction would not be observed by hydra-node"}

-- Check each UTxO entry against the minADAUTxO value.
-- Throws 'DepositTooLow' exception.
rejectLowDeposits :: PParams LedgerEra -> UTxO -> Either (PostTxError Tx) ()
rejectLowDeposits pparams utxo =
  -- The provided and minimum values both derive from the same output, so we can
  -- compare them in a single pass over the UTxO.
  forM_ (UTxO.toList utxo) $ \(i, o) -> do
    let providedValue = UTxO.totalLovelace $ UTxO.singleton i o
        minimumValue = calculateMinimumUTxO shelleyBasedEra pparams $ fromCtxUTxOTxOut o
    when (providedValue < minimumValue) $
      Left (DepositTooLow{providedValue, minimumValue} :: PostTxError Tx)

-- | Reject any UTxO containing a Byron address, which cannot be represented
-- in the Hydra head protocol.
rejectByronAddresses :: UTxO -> Either (PostTxError Tx) ()
rejectByronAddresses utxo =
  case foldMap toByronAddr (UTxO.toList utxo) of
    (addr : _) -> Left (UnsupportedLegacyOutput addr)
    [] -> Right ()
 where
  toByronAddr :: forall a era. (a, TxOut era) -> [Address ByronAddr]
  toByronAddr (_, out) = case txOutAddress out of
    ByronAddressInEra addr -> [addr]
    _ -> []

-- | Reject deposits which could never be claimed: builds a dry-run increment
-- transaction for the drafted deposit and rejects with 'DepositTooLarge' when
-- it would violate layer 1 ledger limits - the maximum transaction size, or
-- the maximum serialized value size of the merged head output.
rejectOversizedDeposit ::
  Ledger.AlonzoEraPParams era =>
  -- | Layer 1 protocol parameters (from 'getPParams' of the wallet, NOT the L2
  -- ledger parameters passed to the draft endpoint).
  PParams era ->
  ChainContext ->
  -- | Spendable UTxO containing the current head output.
  UTxO ->
  HeadId ->
  -- | Current confirmed snapshot, basis for the dry-run increment.
  ConfirmedSnapshot Tx ->
  -- | Drafted (unbalanced) deposit transaction.
  Tx ->
  -- | Upper validity slot for the dry-run increment.
  SlotNo ->
  Either (PostTxError Tx) ()
rejectOversizedDeposit pparams ctx spendableUTxO headId currentSnapshot depositDraftTx upperValiditySlot = do
  dryRunTx <-
    first
      (\err -> FailedToConstructDepositTx{failureReason = "increment dry-run: " <> show err})
      (dryRunIncrementTx ctx spendableUTxO headId currentSnapshot depositDraftTx upperValiditySlot)
  let estimatedTxSize = fromIntegral (BS.length (serialiseToCBOR dryRunTx)) + incrementTxBalancingMargin
      maximumTxSize = fromIntegral (pparams ^. ppMaxTxSizeL)
      -- The dry-run increment has exactly one output: the merged head output.
      estimatedValueSize = foldr (max . serializedValueSize pparams . txOutValue) 0 (txOuts' dryRunTx)
      maximumValueSize = fromIntegral (pparams ^. ppMaxValSizeL)
  when (estimatedTxSize > maximumTxSize || estimatedValueSize > maximumValueSize) $
    Left DepositTooLarge{estimatedTxSize, maximumTxSize, estimatedValueSize, maximumValueSize}

-- | Serialized size of a value, computed exactly like the ledger's
-- OutputTooBigUTxO check. NOTE: Keep in sync with
-- 'Cardano.Ledger.Alonzo.Rules.validateOutputTooBigUTxO'.
serializedValueSize :: Ledger.EraPParams era => PParams era -> Value -> Natural
serializedValueSize pparams =
  fromIntegral . BSL.length . serialize (pvMajor (pparams ^. ppProtocolVersionL)) . toLedgerValue

-- | Byte headroom added to the unbalanced dry-run increment transaction when
-- comparing against the maximum transaction size, covering what 'coverFee' and
-- 'sign' add to the real increment: a fee input (~40 bytes), a collateral
-- input (~40 bytes), an ada-only change output (~70 bytes), the script
-- integrity hash (~37 bytes), the fee field (~5 bytes), one key witness (~102
-- bytes), and wider integer encodings for the estimated execution units,
-- snapshot number and validity slot (~40 bytes) - around 334 bytes in total.
-- We add some overhead and use 512 just to be more safe.
incrementTxBalancingMargin :: Natural
incrementTxBalancingMargin = 512

finalizeTxWith :: MonadThrow m => TinyWallet m -> UTxO -> L1Parameters -> Tx -> m L1Tx
finalizeTxWith wallet inputs params draft =
  signBalanced wallet $ balanceDraft wallet inputs params draft (`FailedToPostTx` draft)

-- | Keep the original template for wallet errors. The upgraded body may
-- have Dijkstra-only fields even when it came from a Conway template.
balanceDraft ::
  Monad m =>
  TinyWallet m ->
  UTxO ->
  L1Parameters ->
  Tx ->
  (Text -> PostTxError Tx) ->
  ExceptT (PostTxError Tx) m L1Tx
balanceDraft wallet inputs params partialTx onUpgradeError = case params of
  ConwayParameters pp -> do
    result <- lift $ coverFee wallet pp inputs partialTx
    ConwayTx <$> liftEither (first (walletError inputs partialTx) result)
  DijkstraParameters pp -> do
    draft <- liftEither $ first onUpgradeError $ upgradeDraft partialTx
    balanceDijkstra wallet inputs pp draft (Just partialTx)

balanceDijkstra ::
  Monad m =>
  TinyWallet m ->
  UTxO ->
  PParams Ledger.DijkstraEra ->
  Api.Tx Api.DijkstraEra ->
  Maybe Tx ->
  ExceptT (PostTxError Tx) m L1Tx
balanceDijkstra wallet inputs pp draft original = do
  result <- lift $ coverFee wallet pp (upgradeUTxO inputs) draft
  DijkstraTx <$> liftEither (first report result)
 where
  report err = case original <|> rightToMaybe (asConwayTx draft) of
    Just tx -> walletError inputs tx err
    Nothing -> FailedToPostL1Tx (show err) (l1TxId draft)

signBalanced :: MonadThrow m => TinyWallet m -> ExceptT (PostTxError Tx) m L1Tx -> m L1Tx
signBalanced wallet action =
  runExceptT action >>= \case
    Left err -> throwIO err
    Right (ConwayTx tx) -> pure $ ConwayTx $ sign wallet tx
    Right (DijkstraTx tx) -> pure $ DijkstraTx $ sign wallet tx

walletError :: UTxO -> Tx -> ErrCoverFee -> PostTxError Tx
walletError headUTxO failingTx = \case
  ErrNoFuelUTxOFound -> NoFuelUTXOFound{failingTx}
  ErrNotEnoughFunds{} -> NotEnoughFuel{failingTx}
  ErrScriptExecutionFailed{redeemerPointer, scriptFailure} ->
    ScriptFailedInWallet{redeemerPtr = redeemerPointer, failureReason = scriptFailure, failingTx}
  ErrMissingScript{scriptHash, purpose} ->
    ScriptFailedInWallet{redeemerPtr = purpose, failureReason = "Missing script witness for " <> scriptHash, failingTx}
  err -> InternalWalletError{headUTxO, reason = show err, failingTx}

-- * Following the Chain

-- | A /handler/ that takes care of following the chain.
data ChainSyncHandler m = ChainSyncHandler
  { onRollForward :: forall era. Exp.IsEra era => BlockHeader -> [Api.Tx era] -> m ()
  , onRollBackward :: ChainPoint -> m ()
  }

-- | Conversion of a slot number to a time failed. This can be usually be
-- considered an internal error and may be happening because the used era
-- history is too old.
data TimeConversionException = TimeConversionException
  { slotNo :: SlotNo
  , reason :: Text
  }
  deriving stock (Eq, Show)
  deriving anyclass (Exception)

-- | Creates a `ChainSyncHandler` that can notify the given `callback` of events happening
-- on-chain.
--
-- This forms the other half of a `ChainComponent` along with `mkChain` but is decoupled from
-- actual interactions with the chain.
--
-- A `TimeHandle` is needed to do `SlotNo -> POSIXTime` conversions for 'Tick' events.
--
-- Throws 'TimeConversionException' when a received block's 'SlotNo' cannot be
-- converted to a 'UTCTime' with the given 'TimeHandle'.
chainSyncHandler ::
  forall m.
  (MonadSTM m, MonadThrow m) =>
  -- | Tracer for logging
  Tracer m CardanoChainLog ->
  ChainCallback Tx m ->
  -- | Means to acquire a 'TimeHandle' able to convert the given slot.
  (SlotNo -> GetTimeHandle m) ->
  -- | Contextual information about our chain connection.
  ChainContext ->
  LocalChainState m Tx ->
  -- | A chain-sync handler to use in a local-chain-sync client.
  ChainSyncHandler m
chainSyncHandler tracer callback getTimeHandle ctx localChainState =
  ChainSyncHandler
    { onRollBackward
    , onRollForward
    }
 where
  ChainContext{networkId} = ctx
  LocalChainState{rollback, getLatest, pushNew} = localChainState

  onRollBackward :: ChainPoint -> m ()
  onRollBackward point = do
    traceWith tracer $ RolledBackward{point}
    let slotNo = fromMaybe 0 (chainPointToSlotNo point)
    timeHandle <- getTimeHandle slotNo
    case slotToUTCTime timeHandle slotNo of
      Left reason ->
        throwIO TimeConversionException{slotNo, reason}
      Right utcTime -> do
        rolledBackChainState <- atomically $ rollback (chainSlotFromPoint point)
        callback Rollback{rolledBackChainState, chainTime = utcTime}

  onRollForward :: forall era. Exp.IsEra era => BlockHeader -> [Api.Tx era] -> m ()
  onRollForward header receivedTxs = do
    let point = getChainPoint header
    traceWith tracer $
      RolledForward
        { point
        , receivedTxIds = l1TxId <$> receivedTxs
        }

    timeHandle <- getTimeHandle $ fromMaybe 0 (chainPointToSlotNo point)

    forM_ receivedTxs $ \tx -> do
      (mEvent, diagnostic) <- maybeObserveSomeTx timeHandle point tx
      forM_ diagnostic $ traceWith tracer
      forM_ mEvent callback

    case chainPointToSlotNo point of
      Nothing -> pure ()
      Just slotNo -> do
        case slotToUTCTime timeHandle slotNo of
          Left reason ->
            throwIO TimeConversionException{slotNo, reason}
          Right utcTime -> do
            callback (Tick{chainTime = utcTime, chainPoint = point})

  maybeObserveSomeTx :: Exp.IsEra era => TimeHandle -> ChainPoint -> Api.Tx era -> m (Maybe (ChainEvent Tx), Maybe CardanoChainLog)
  maybeObserveSomeTx timeHandle point tx = atomically $ do
    ChainStateAt{spendableUTxO} <- getLatest
    let (observation, malformed) = observeHeadTxWithReason networkId (observationInputs spendableUTxO tx) tx
        diagnostic = ObservedMalformedInitTx (l1TxId tx) <$> malformed
        outputs = Cardano.utxoFromTx tx
        produced = compatibleUTxO outputs
    case convertObservation timeHandle observation of
      Nothing -> pure (Nothing, diagnostic)
      Just observedTx
        | UTxO.size produced < UTxO.size outputs
        , not (hasRequiredOutput observedTx produced) ->
            pure (Nothing, Just $ UnsupportedObservationOutput (l1TxId tx))
        | otherwise -> do
            let newChainState =
                  ChainStateAt
                    { spendableUTxO = replaceOutputs (Cardano.txIns' tx) produced spendableUTxO
                    , recordedAt = Just point
                    }
            pushNew newChainState
            pure (Just Observation{observedTx, newChainState}, diagnostic)

-- | Never announce a transition without retaining the output needed to
-- follow it. Unrelated change may use a script the Head cannot represent.
hasRequiredOutput :: OnChainTx Tx -> UTxO -> Bool
hasRequiredOutput observed produced = case observed of
  OnDepositTx{depositTxId} -> isJust $ UTxO.resolveTxIn (TxIn depositTxId (Cardano.TxIx 0)) produced
  OnInitTx{headId} -> keepsHead headId
  OnIncrementTx{headId} -> keepsHead headId
  OnDecrementTx{headId} -> keepsHead headId
  OnCloseTx{headId} -> keepsHead headId
  OnContestTx{headId} -> keepsHead headId
  OnPartialFanoutTx{headId} -> keepsHead headId
  OnFanoutTx{} -> True
  OnRecoverTx{} -> True
 where
  keepsHead headId = any (\out -> Cardano.isScriptTxOut Head.validatorScript out && findStateToken out == Just headId) $ UTxO.txOutputs produced

-- | Upgrade only the cached outputs spent by this transaction. A Dijkstra
-- transaction can spend outputs created before the hard fork.
observationInputs :: forall era. Exp.IsEra era => UTxO -> Api.Tx era -> UTxO.UTxO era
observationInputs utxo tx = case Exp.useEra @era of
  Exp.ConwayEra -> utxo
  Exp.DijkstraEra -> UTxO.fromList $ do
    input <- Cardano.txIns' tx
    out <- maybeToList $ UTxO.resolveTxIn input utxo
    pure (input, upgradeOutput out)

convertObservation :: TimeHandle -> HeadObservation -> Maybe (OnChainTx Tx)
convertObservation TimeHandle{slotToUTCTime} = \case
  NoHeadTx -> Nothing
  Init InitObservation{headId, headSeed, headParameters, participants} ->
    pure OnInitTx{headId, headSeed, headParameters, participants}
  Deposit DepositObservation{headId, depositTxId, deposited, created, deadline} -> do
    createdTime <- either (const Nothing) Just $ slotToUTCTime created
    pure $ OnDepositTx{headId, depositTxId, deposited, created = createdTime, deadline}
  Recover RecoverObservation{headId, recoveredTxId, recoveredUTxO} ->
    pure OnRecoverTx{headId, recoveredTxId, recoveredUTxO}
  Increment IncrementObservation{headId, newVersion, depositTxId, snapshotNumber, signatures} ->
    pure OnIncrementTx{headId, newVersion, depositTxId, snapshotNumber, signatures}
  Decrement DecrementObservation{headId, newVersion, distributedUTxO, snapshotNumber, signatures} ->
    pure OnDecrementTx{headId, newVersion, distributedUTxO, snapshotNumber, signatures}
  Close CloseObservation{headId, snapshotNumber, contestationDeadline, signatures} ->
    pure OnCloseTx{headId, snapshotNumber, contestationDeadline, signatures}
  Contest ContestObservation{contestationDeadline, headId, snapshotNumber, signatures} ->
    pure OnContestTx{contestationDeadline, headId, snapshotNumber, signatures}
  Fanout FanoutObservation{headId, fanoutUTxO} ->
    pure OnFanoutTx{headId, fanoutUTxO}
  FinalPartialFanout FanoutObservation{headId, fanoutUTxO} ->
    pure OnFanoutTx{headId, fanoutUTxO}
  PartialFanout PartialFanoutObservation{headId, distributedOutputs} ->
    pure OnPartialFanoutTx{headId, distributedOutputs}

prepareTxToPost ::
  forall m.
  (MonadSTM m, MonadThrow (STM m)) =>
  TimeHandle ->
  ChainContext ->
  -- | Spendable UTxO
  UTxOType Tx ->
  PostChainTx Tx ->
  STM m Tx
prepareTxToPost timeHandle ctx spendableUTxO tx =
  case tx of
    -- InitTx is handled in mkChain.postTx before reaching this function.
    InitTx{} -> throwSTM (NoSeedInput @Tx)
    IncrementTx{headSeed, headId, headParameters, incrementingSnapshot} -> do
      (currentSlot, currentTime) <- throwLeft currentPointInTime
      (deadline, build) <-
        case prepareIncrement ctx spendableUTxO (headSeed, headId) headParameters incrementingSnapshot of
          Left err -> throwSTM (FailedToConstructIncrementTx{failureReason = show err} :: PostTxError Tx)
          Right prepared -> pure prepared
      let HeadParameters{contestationPeriod} = headParameters
          effectiveDelay = min (toNominalDiffTime contestationPeriod) maxGraceTime
          -- Claim requires the whole validity interval to end by the deposit deadline.
          upperBoundTime = min (addUTCTime effectiveDelay currentTime) deadline
      upperBound <- throwLeft $ slotFromUTCTime upperBoundTime
      -- The upper bound is exclusive and inclusion must occur after the chain tip.
      when (upperBound <= currentSlot + 1) $
        throwSTM
          ( FailedToConstructIncrementTx
              { failureReason = show IncrementValidityExpired{currentSlot, upperValiditySlot = upperBound}
              } ::
              PostTxError Tx
          )
      pure $ build upperBound
    RecoverTx{headId, recoverTxId, deadline} -> do
      case recover ctx headId recoverTxId spendableUTxO (fromChainSlot deadline) of
        Left err -> throwIO (FailedToConstructRecoverTx{failureReason = show err} :: PostTxError Tx)
        Right recoverTx' -> pure recoverTx'
    DecrementTx{headSeed, headId, headParameters, decrementingSnapshot} ->
      case decrement ctx spendableUTxO (headSeed, headId) headParameters decrementingSnapshot of
        Left err -> throwIO (FailedToConstructDecrementTx{failureReason = show err} :: PostTxError Tx)
        Right decrementTx' -> pure decrementTx'
    CloseTx{headId, headParameters, openVersion, closingSnapshot} -> do
      (currentSlot, currentTime) <- throwLeft currentPointInTime
      let HeadParameters{contestationPeriod} = headParameters
      upperBound <- calculateTxUpperBoundFromContestationPeriod currentTime contestationPeriod
      case close ctx spendableUTxO headId headParameters openVersion closingSnapshot currentSlot upperBound of
        Left err -> throwIO (FailedToConstructCloseTx{failureReason = show err} :: PostTxError Tx)
        Right closeTx -> pure closeTx
    ContestTx{headId, headParameters, openVersion, contestingSnapshot} -> do
      (currentSlot, currentTime) <- throwLeft currentPointInTime
      let HeadParameters{contestationPeriod} = headParameters
      target@(_, ClosedThreadOutput{closedContestationDeadline}) <-
        throwContestError $ closedThreadOutputOf spendableUTxO headId
      let effectiveDelay = min (toNominalDiffTime contestationPeriod) maxGraceTime
          -- A node that observes the close late can be nearer the deadline than the grace time.
          upperBoundTime = min (addUTCTime effectiveDelay currentTime) (posixToUTCTime closedContestationDeadline)
      upperBoundSlot <- throwLeft $ slotFromUTCTime upperBoundTime
      when (upperBoundSlot <= currentSlot + 1) $
        throwContestError $
          Left ContestValidityExpired{currentSlot, upperValiditySlot = upperBoundSlot}
      throwContestError $
        contestWithOutput ctx target contestationPeriod openVersion contestingSnapshot (upperBoundSlot, upperBoundTime)
    -- These are handled in mkChain.postTx before reaching this function.
    FanoutTx{} -> throwSTM (FailedToConstructFanoutTx :: PostTxError Tx)
    FinalPartialFanoutTx{} -> throwSTM (FailedToConstructPartialFanoutTx :: PostTxError Tx)
    PartialFanoutTx{} -> throwSTM (FailedToConstructPartialFanoutTx :: PostTxError Tx)
 where
  -- XXX: Might want a dedicated exception type here
  throwLeft :: Either Text a -> STM m a
  throwLeft = either (throwSTM . userError . toString) pure

  throwContestError :: Either ContestTxError a -> STM m a
  throwContestError = either (\err -> throwSTM (FailedToConstructContestTx{failureReason = show err} :: PostTxError Tx)) pure

  TimeHandle{currentPointInTime, slotFromUTCTime} = timeHandle

  -- See ADR21 for context
  calculateTxUpperBoundFromContestationPeriod currentTime contestationPeriod = do
    let effectiveDelay = min (toNominalDiffTime contestationPeriod) maxGraceTime
    let upperBoundTime = addUTCTime effectiveDelay currentTime
    upperBoundSlot <- throwLeft $ slotFromUTCTime upperBoundTime
    pure (upperBoundSlot, upperBoundTime)

-- | Whether a fanout distributing this many outputs can be verified on chain at
-- all, and so is worth building.
--
-- Above 'Accumulator.deployedFanoutBatchSize' the head validator rejects the
-- membership proof however cheap the transaction is, and building the
-- transaction means computing that proof over the whole set — discarded on every
-- fanout step. Callers guard on this rather than passing the built transaction
-- and discarding it, so the expensive call is unreachable rather than merely
-- unforced.
canBeVerifiedOnChain :: Int -> Bool
canBeVerifiedOnChain numOutputs =
  numOutputs <= Accumulator.deployedFanoutBatchSize

-- | Binary search for the largest chunk size in @[1..maxChunk]@ for which
-- 'tryTx' returns 'Just'. Assumes the predicate is monotone: if size @n@ fits,
-- all sizes @< n@ also fit. Uses upper-mid so the search terminates correctly
-- when @hi = lo + 1@. 'tryTx' may throw to abort the search early.
findLargestFitting ::
  Monad m =>
  -- | Construct and check a transaction; Just tx = fits, Nothing = doesn't fit; may throw on structural failure
  (Int -> m (Maybe tx)) ->
  -- | Upper bound of chunk sizes to search (inclusive)
  Int ->
  m (Maybe tx)
findLargestFitting tryTx = go Nothing 1
 where
  go best lo hi
    | lo > hi = pure best
    | otherwise = do
        let mid = (lo + hi + 1) `div` 2 -- ceiling division: biases toward hi so we test the larger candidate first
        tryTx mid >>= \case
          Just tx -> go (Just tx) (mid + 1) hi
          Nothing -> go best lo (mid - 1)

-- | Check whether a transaction fits within protocol size and script execution
-- limits. Size check is cheap so it short-circuits before the expensive UPLC
-- evaluation. Structural errors (script failures, protocol parameter conversion
-- errors) are traced via the provided tracer; transient misses (size exceeded,
-- budget overrun) are silent.
fitsTx ::
  Monad m =>
  Tracer m CardanoChainLog ->
  (Api.Tx era -> m Bool) ->
  (Api.Tx era -> Api.UTxO era -> m (Either EvaluationError EvaluationReport)) ->
  Api.UTxO era ->
  Api.Tx era ->
  m Bool
fitsTx tracer withinSizeLimits evalCosts evalUTxO tx = do
  withinSize <- withinSizeLimits tx
  if withinSize
    then
      evalCosts tx evalUTxO >>= \case
        Left TransactionBudgetOverspent{} -> pure False
        Left (PParamsConversion err) -> False <$ traceWith tracer PartialFanoutFailed{reason = show err}
        Right report ->
          let failures = Map.filter isLeft report
           in if Map.null failures
                then pure True
                else False <$ traceWith tracer PartialFanoutFailed{reason = renderEvaluationReport failures}
    else pure False

-- | Where the chunks searched by 'findFittingFanoutTx' are drawn from.
data FanoutChunkSource
  = -- | The head's whole remaining UTxO. Only the preferred transaction, if any,
    -- may distribute all of it; a partial fanout must leave an output behind
    -- ('mustNotBeLastBatch').
    RemainingUTxO (Maybe Tx)
  | -- | A strict subset of the remaining UTxO, so a chunk may cover all of it;
    -- 'Hydra.HeadLogic.nextFanoutStep' keeps it strict. 'utxoForProof' is the
    -- set the on-chain datum commits to.
    SelectedUTxO {utxoForProof :: UTxO}

-- | Try to finish first. Otherwise reuse the last batch size if it still
-- fits, or search for the largest smaller batch. Without a matching batch
-- search the full allowed range. Return the refreshed parameters, the number
-- of outputs distributed and the transaction. If parameters change, retry once with
-- the new parameters. A second change aborts this step without posting.
--
-- Error mapping:
--   * 'StaleChainState' from 'preparePartialFanout' → 'StalePartialFanoutTx' (race
--     condition; HeadLogic silently ignores it and the chain observation loop
--     triggers the correct next step).
--   * Any other 'PartialFanoutError' → 'FailedToConstructPartialFanoutTx'
--     (structural mismatch that will not resolve on retry).
--   * No chunk fits within budget → 'FailedToConstructPartialFanoutTx'
--     (budget exhaustion; also not a race condition).
findFittingFanoutTx ::
  forall m.
  MonadThrow m =>
  Tracer m CardanoChainLog ->
  TinyWallet m ->
  ChainContext ->
  -- | Spendable UTxO containing head output
  UTxO ->
  -- | Seed TxIn
  TxIn ->
  Maybe (FanoutBatch Tx) ->
  FanoutChunkSource ->
  -- | UTxOs to distribute
  UTxO ->
  -- | Contestation deadline as SlotNo
  SlotNo ->
  m (L1Parameters, Int, Tx)
findFittingFanoutTx tracer TinyWallet{getPParams, evaluateScriptCosts, isTxWithinSizeLimits} ctx spendableUTxO seedTxIn previous source fullUTxO deadlineSlot =
  getPParams >>= search (1 :: Int)
 where
  -- All candidates must use the same limits for binary search to work.
  -- Recheck even a miss, since a change may also make a larger batch possible.
  search retries pparams = do
    best <- findBest pparams
    current <- getPParams
    if
      | current == pparams -> case best of
          Just (count, tx) -> pure (current, count, tx)
          Nothing -> throwIO (FailedToConstructPartialFanoutTx @Tx)
      | retries > 0 -> search (retries - 1) current
      | otherwise -> do
          traceWith tracer PartialFanoutFailed{reason = "Protocol parameters changed again during fanout sizing"}
          throwIO (FailedToConstructPartialFanoutTx @Tx)

  (ePreferred, proofUTxO, maxChunkSize) = case source of
    RemainingUTxO preferred -> (preferred, fullUTxO, UTxO.size fullUTxO - 1)
    SelectedUTxO{utxoForProof} -> (Nothing, utxoForProof, UTxO.size fullUTxO)

  findBest pparams = maybe (findFallback pparams) tryPreferred ePreferred
   where
    tryPreferred tx = fits pparams tx >>= bool (findFallback pparams) (pure (Just (UTxO.size fullUTxO, tx)))

  -- Reading the head output and verifying its accumulator does not depend on the
  -- chunk size, so it happens once here rather than per candidate. There is
  -- nothing to prepare when no chunk size is in range: preparing anyway would
  -- turn a stale chain state into 'StalePartialFanoutTx', which HeadLogic
  -- ignores, where there is in fact no chunk to post and the caller should hear
  -- the terminal 'FailedToConstructPartialFanoutTx'. Note that HeadLogic only
  -- reverts the head on that error while nothing has been distributed yet, so
  -- this restores the revert on the 'FanoutTx' path and, on the
  -- 'FinalPartialFanoutTx' path, only the client error.
  findFallback pparams
    | searchRange < 1 = pure Nothing
    | otherwise = do
        plan@PartialFanoutPlan{headUTxO = (TxIn parent _, _)} <- orThrow $ preparePartialFanout spendableUTxO seedTxIn proofUTxO fullUTxO
        let trySize = tryChunk plan
        case previous of
          Just (FanoutBatch previousId count) | previousId == parent -> do
            let n = min count searchRange
            trySize n >>= \case
              Just candidate -> pure $ Just candidate
              Nothing -> findLargestFitting trySize (n - 1)
          _ -> findLargestFitting trySize searchRange
   where
    searchRange = min maxChunkSize Accumulator.deployedFanoutBatchSize

    -- A chunk the head output cannot cover is a miss, not a failure: a
    -- smaller one may still fit. Throwing here abandons the whole search and
    -- distributes nothing, see issue #2334.
    tryChunk plan n = do
      candidate@(_, tx) <- orThrow $ partialFanoutFromPlan ctx plan n deadlineSlot
      bool Nothing (Just candidate) <$> fits pparams tx

  orThrow :: Either PartialFanoutError a -> m a
  orThrow = either handleErr pure
   where
    handleErr err = do
      traceWith tracer PartialFanoutFailed{reason = show err}
      throwIO $ case err of
        StaleChainState -> StalePartialFanoutTx @Tx
        -- Everything else stays terminal, including 'CannotFindHeadOutput'.
        -- A missing head output usually does mean another fanout consumed it,
        -- which is benign, but 'StalePartialFanoutTx' is silently ignored by
        -- HeadLogic: reporting it that way would also swallow the cases where the
        -- output is missing for some other reason, losing both the revert to
        -- 'Closed' and the client notification.
        _ -> FailedToConstructPartialFanoutTx @Tx

  fits params candidate = case params of
    ConwayParameters pp -> fitsTx tracer (isTxWithinSizeLimits pp) (evaluateScriptCosts pp) evalUTxO candidate
    DijkstraParameters pp -> case upgradeDraft candidate of
      Left reason -> throwIO $ FailedToPostTx reason candidate
      Right draft -> fitsTx tracer (isTxWithinSizeLimits pp) (evaluateScriptCosts pp) dijkstraUTxO draft

  dijkstraUTxO = upgradeUTxO evalUTxO

  evalUTxO = spendableUTxO <> getKnownUTxO ctx

-- | Maximum delay we put on the upper bound of transactions to fit into a block.
-- NOTE: This is highly depending on the network. If the security parameter and
-- epoch length result in a short horizon, this is problematic.
maxGraceTime :: NominalDiffTime
maxGraceTime = 200

--
-- Tracing
--

data StartingDecision
  = FromProvided ChainPoint
  | FromTip ChainPoint
  | FromPersisted
      { chainPoint :: ChainPoint
      , startChainFromSet :: Bool
      -- ^ Whether the user-provided --start-chain-from point was set
      -- but ignored, because it was older than persisted points.
      }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

data CardanoChainLog
  = ToPost {toPost :: PostChainTx Tx}
  | PostingTx {txId :: TxId}
  | PostedTx {txId :: TxId}
  | PostingFailed {tx :: Tx, postTxError :: PostTxError Tx}
  | DijkstraPostingFailed {txId :: TxId, reason :: Text}
  | RolledForward {point :: ChainPoint, receivedTxIds :: [TxId]}
  | RolledBackward {point :: ChainPoint}
  | Wallet TinyWalletLog
  | StartingChainDecision StartingDecision
  | BlockfrostRateLimit
  | BlockfrostTransientError {reason :: Text, retryDelay :: Int}
  | PartialFanoutFailed {reason :: Text}
  | UnsupportedObservationOutput {txId :: TxId}
  | -- | A transaction minted a head's tokens but carries a datum this node
    -- cannot use, so it was not observed as an init. The head minting policy
    -- constrains none of the datum fields involved.
    ObservedMalformedInitTx {txId :: TxId, notAnInitReason :: NotAnInitReason}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)
