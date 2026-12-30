{-# LANGUAGE DuplicateRecordFields #-}

-- | Companion tiny-wallet for the direct chain component. This module provide
-- some useful utilities to tracking the wallet's UTXO, and accessing it
module Hydra.Chain.Direct.Wallet where

import Hydra.Prelude

import Cardano.Api qualified as Cardano
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Ledger (ExUnits)
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Address qualified as Ledger
import Cardano.Ledger.Alonzo.Plutus.Context (ContextError, EraPlutusContext)
import Cardano.Ledger.Alonzo.Plutus.TxInfo (AlonzoContextError)
import Cardano.Ledger.Alonzo.Scripts (
  AlonzoEraScript (..),
  AsIx (..),
  plutusScriptLanguage,
 )
import Cardano.Ledger.Alonzo.Tx (hashScriptIntegrity, mkScriptIntegrity)
import Cardano.Ledger.Alonzo.TxWits (
  Redeemers (..),
 )
import Cardano.Ledger.Alonzo.UTxO (AlonzoEraUTxO, AlonzoScriptsNeeded)
import Cardano.Ledger.Api (
  AlonzoEraTx,
  IsPhase2Valid (..),
  PParams,
  TransactionScriptFailure (..),
  bodyTxL,
  calcMinFeeTx,
  coinTxOutL,
  collateralInputsTxBodyL,
  ensureMinCoinTxOut,
  evalTxExUnits,
  feeTxBodyL,
  getMinCoinTxOut,
  inputsTxBodyL,
  isPhase2ValidTxL,
  outputsTxBodyL,
  rdmrsTxWitsL,
  scriptIntegrityHashTxBodyL,
  witsTxL,
  pattern SpendingPurpose,
 )
import Cardano.Ledger.Api.UTxO (ScriptsNeeded, getScriptsHashesNeeded, getScriptsNeeded, getScriptsProvided)
import Cardano.Ledger.Babbage.Collateral (collOuts)
import Cardano.Ledger.BaseTypes (Inject)
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Core (TxLevel (..), ppMaxTxSizeL)
import Cardano.Ledger.Core qualified as Core
import Cardano.Ledger.Core qualified as Ledger
import Cardano.Ledger.Shelley.API (unUTxO)
import Cardano.Ledger.Shelley.API qualified as Ledger
import Cardano.Ledger.Shelley.UTxO (txouts)
import Cardano.Ledger.State (ScriptsProvided (..))
import Cardano.Ledger.Val (invert, isAdaOnly)
import Cardano.Slotting.EpochInfo (EpochInfo)
import Cardano.Slotting.Time (SystemStart (..))
import Control.Concurrent.Class.MonadSTM (readTVarIO, writeTVar)
import Control.Lens (view, (%~), (.~), (^.))
import Control.Tracer.JSON (Tracer, traceWith)
import Data.ByteString qualified as BS
import Data.Default (def)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Secret (Secret, withSecret)
import Data.Sequence.Strict ((|>))
import Data.Set qualified as Set
import Data.Text qualified as Text
import Hydra.Cardano.Api (
  BlockHeader,
  CardanoSigningKey,
  ChainPoint,
  LedgerEra,
  NetworkId,
  PaymentCredential (PaymentCredentialByKey),
  PaymentKey,
  SerialiseAsCBOR (serialiseToCBOR),
  ShelleyAddr,
  StakeAddressReference (NoStakeAddress),
  VerificationKey,
  fromLedgerTx,
  fromLedgerTxIn,
  getChainPoint,
  makeShelleyAddress,
  shelleyAddressInEra,
  signTxWith,
  toLedgerAddr,
  toLedgerTx,
  verificationKeyHash,
 )
import Hydra.Cardano.Api qualified as Api
import Hydra.Chain.Backend (L1Parameters)
import Hydra.Ledger.Cardano.Evaluate (EvaluationError, EvaluationReport, evaluateTxWith)
import Hydra.Tx.Utils (toHeadOutput)

type Address = Ledger.Addr
type TxIn = Ledger.TxIn
type TxOut = Ledger.TxOut LedgerEra

-- | A 'TinyWallet' is a small abstraction of a wallet with basic UTXO
-- management. The wallet is assumed to have only one address, and only one UTXO
-- at that address. It can sign transactions and keeps track of its UTXO behind
-- the scene.
--
-- The wallet is connecting to the node initially and when asked to 'reset'.
-- Otherwise it can be fed blocks via 'update' as the chain rolls forward.
data TinyWallet m = TinyWallet
  { getUTxO :: STM m (Map TxIn TxOut)
  -- ^ Return all known UTxO addressed to this wallet.
  , getSeedInput :: STM m (Maybe Api.TxIn)
  -- ^ Returns the /seed input/
  -- This is the special input needed by `Direct` chain component to initialise
  -- a head
  , sign :: forall era. (Exp.IsEra era, Cardano.IsShelleyBasedEra era) => Cardano.Tx era -> Cardano.Tx era
  , coverFee ::
      forall era.
      (Exp.IsEra era, Ledger.ApplyTx (Exp.LedgerEra era)) =>
      PParams (Exp.LedgerEra era) ->
      UTxO.UTxO era ->
      Cardano.Tx era ->
      m (Either ErrCoverFee (Cardano.Tx era))
  , evaluateScriptCosts ::
      forall era.
      Exp.IsEra era =>
      PParams (Exp.LedgerEra era) ->
      Cardano.Tx era ->
      UTxO.UTxO era ->
      m (Either EvaluationError EvaluationReport)
  , isTxWithinSizeLimits ::
      forall era.
      Exp.IsEra era =>
      PParams (Exp.LedgerEra era) ->
      Cardano.Tx era ->
      m Bool
  , getPParams :: m L1Parameters
  -- ^ Query the current L1 era and its parameters together.
  , reset :: m ()
  -- ^ Re-initialize the wallet against the latest tip of the node and start to
  -- ignore 'update' calls until reaching that tip.
  , update :: forall era. Exp.IsEra era => BlockHeader -> [Cardano.Tx era] -> m ()
  -- ^ Update the wallet state given a block and list of txs. May be ignored if
  -- wallet is still initializing.
  }

data WalletInfoOnChain = WalletInfoOnChain
  { walletUTxO :: Map TxIn TxOut
  , systemStart :: SystemStart
  , tip :: ChainPoint
  -- ^ Latest point on chain the wallet knows of.
  }

type ChainQuery m = Api.Address ShelleyAddr -> m WalletInfoOnChain

-- | Create a new tiny wallet handle.
newTinyWallet ::
  -- | A tracer for logging
  Tracer IO TinyWalletLog ->
  -- | Network identifier to generate our address.
  NetworkId ->
  -- | Credentials of the wallet. The signing-key half is wrapped in
  -- 'Secret' to prevent accidental serialisation or logging.
  (VerificationKey PaymentKey, Secret CardanoSigningKey) ->
  -- | A function to query UTxO, pparams, system start and epoch info from the
  -- node. Initially and on demand later.
  ChainQuery IO ->
  IO (EpochInfo (Either Text)) ->
  -- | A means to query some pparams.
  IO L1Parameters ->
  IO (TinyWallet IO)
newTinyWallet tracer networkId (vk, sk) queryWalletInfo queryEpochInfo querySomePParams = do
  walletInfoVar <- newLabelledTVarIO "tiny-wallet" =<< initialize
  let getUTxO = readTVar walletInfoVar <&> walletUTxO
  pure
    TinyWallet
      { getUTxO
      , getSeedInput = fmap (fromLedgerTxIn . fst) . findFuelUTxO <$> getUTxO
      , sign = \tx -> withSecret sk (`signTxWith` tx)
      , coverFee = \pparams lookupUTxO partialTx -> do
          WalletInfoOnChain{walletUTxO, systemStart} <- readTVarIO walletInfoVar
          epochInfo <- queryEpochInfo
          pure $ coverFeeWith pparams systemStart epochInfo lookupUTxO (fuelInEra partialTx walletUTxO) partialTx
      , evaluateScriptCosts = \pparams tx lookupUTxO -> do
          WalletInfoOnChain{systemStart} <- readTVarIO walletInfoVar
          epochInfo <- queryEpochInfo
          pure $ evaluateTxWith systemStart epochInfo pparams tx lookupUTxO
      , isTxWithinSizeLimits = \pparams tx -> do
          pure $ withinLimits pparams tx
      , getPParams = querySomePParams
      , reset = initialize >>= atomically . writeTVar walletInfoVar
      , update = \header txs -> do
          let point = getChainPoint header
          walletTip <- atomically $ readTVar walletInfoVar <&> \WalletInfoOnChain{tip} -> tip
          if point < walletTip
            then traceWith tracer $ SkipUpdate{point}
            else do
              traceWith tracer $ BeginUpdate{point}
              utxo' <- atomically $ do
                walletInfo@WalletInfoOnChain{walletUTxO} <- readTVar walletInfoVar
                let utxo' = applyTxs txs (== ledgerAddress) walletUTxO
                writeTVar walletInfoVar $ walletInfo{walletUTxO = utxo', tip = point}
                pure utxo'
              traceWith tracer $ EndUpdate (UTxO.fromShelleyUTxO Api.shelleyBasedEra (Ledger.UTxO utxo'))
      }
 where
  -- The wallet tracks Conway-compatible outputs with their original keys.
  fuelInEra :: forall era. Exp.IsEra era => Cardano.Tx era -> Map TxIn TxOut -> Map TxIn (Ledger.TxOut (Exp.LedgerEra era))
  fuelInEra _ = case Exp.useEra @era of
    Exp.ConwayEra -> id
    Exp.DijkstraEra -> Map.map Ledger.upgradeTxOut

  withinLimits :: forall era. Exp.IsEra era => PParams (Exp.LedgerEra era) -> Cardano.Tx era -> Bool
  withinLimits pparams tx =
    Exp.obtainCommonConstraints (Exp.useEra @era) $
      fromIntegral (BS.length $ serialiseToCBOR tx) <= pparams ^. ppMaxTxSizeL

  initialize = do
    traceWith tracer BeginInitialize
    walletInfo@WalletInfoOnChain{walletUTxO, tip} <- queryWalletInfo address
    traceWith tracer $ EndInitialize{initialUTxO = UTxO.fromShelleyUTxO Api.shelleyBasedEra (Ledger.UTxO walletUTxO), tip}
    pure walletInfo

  address =
    makeShelleyAddress networkId (PaymentCredentialByKey $ verificationKeyHash vk) NoStakeAddress

  ledgerAddress = toLedgerAddr $ shelleyAddressInEra @Api.Era Api.shelleyBasedEra address

-- | Apply a block to our wallet. Does nothing if the transaction does not
-- modify the UTXO set, or else, remove consumed utxos and add produced ones.
--
-- To determine whether a produced output is ours, we apply the given function
-- checking the output's address.
applyTxs :: forall era. Exp.IsEra era => [Cardano.Tx era] -> (Address -> Bool) -> Map TxIn TxOut -> Map TxIn TxOut
applyTxs txs isOurs utxo = Exp.obtainCommonConstraints (Exp.useEra @era) $
  flip execState utxo $
    forM_ txs $ \apiTx -> do
      let tx = toLedgerTx apiTx
          body = tx ^. bodyTxL
          -- A failed script spends only collateral and may return change.
          (spent, produced) = case tx ^. isPhase2ValidTxL of
            Phase2Valid -> (body ^. inputsTxBodyL, txouts body)
            Phase2Invalid -> (body ^. collateralInputsTxBodyL, collOuts body)
          ours out = do
            guard $ isOurs $ out ^. Ledger.addrTxOutL
            Api.toLedgerTxOut <$> toHeadOutput (Api.fromLedgerTxOut @era out)
      modify $ Map.union (Map.mapMaybe ours $ unUTxO produced) . (`Map.withoutKeys` spent)

-- | This are all the error that can happen during coverFee.
data ErrCoverFee
  = ErrNotEnoughFunds ChangeError
  | ErrNoFuelUTxOFound
  | ErrUnknownInput {input :: TxIn}
  | ErrScriptExecutionFailed {redeemerPointer :: Text, scriptFailure :: Text}
  | ErrTranslationError (ContextError LedgerEra)
  | ErrMissingScript {scriptHash :: Text, purpose :: Text}
  | ErrMissingExecutionUnits {redeemerPointer :: Text}
  deriving stock (Show)

data ChangeError = ChangeError {inputBalance :: Coin, outputBalance :: Coin}
  deriving stock (Show)

-- | Balance a partial L1 transaction with the ledger rules of its era.
coverFeeWith ::
  forall era.
  (Exp.IsEra era, Ledger.ApplyTx (Exp.LedgerEra era)) =>
  PParams (Exp.LedgerEra era) ->
  SystemStart ->
  EpochInfo (Either Text) ->
  UTxO.UTxO era ->
  Map TxIn (Ledger.TxOut (Exp.LedgerEra era)) ->
  Cardano.Tx era ->
  Either ErrCoverFee (Cardano.Tx era)
coverFeeWith pparams systemStart epochInfo lookupUTxO walletUTxO partialTx =
  Exp.obtainCommonConstraints (Exp.useEra @era) $
    fromLedgerTx <$> coverFee_ pparams systemStart epochInfo (toLedgerMap lookupUTxO) walletUTxO (toLedgerTx partialTx)

toLedgerMap :: Api.IsShelleyBasedEra era => UTxO.UTxO era -> Map TxIn (Ledger.TxOut (Api.ShelleyLedgerEra era))
toLedgerMap = unUTxO . UTxO.toShelleyUTxO Api.shelleyBasedEra

-- | Cover fee for a transaction body using the given UTXO set. This calculate
-- necessary fees and augments inputs / outputs / collateral accordingly to
-- cover for the transaction cost and get the change back.
coverFee_ ::
  forall era.
  ( EraPlutusContext era
  , Ledger.EraCertState era
  , Ledger.ApplyTx era
  , AlonzoEraTx era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  , AlonzoEraUTxO era
  , Inject (AlonzoContextError era) (ContextError era)
  ) =>
  PParams era ->
  SystemStart ->
  EpochInfo (Either Text) ->
  Map TxIn (Ledger.TxOut era) ->
  Map TxIn (Ledger.TxOut era) ->
  Ledger.Tx TopTx era ->
  Either ErrCoverFee (Ledger.Tx TopTx era)
coverFee_ pparams systemStart epochInfo lookupUTxO walletUTxO partialTx = do
  let body = partialTx ^. bodyTxL
  let wits = partialTx ^. witsTxL
  (feeTxIn, feeTxOut) <- findUTxOToPayFees walletUTxO

  let newInputs = body ^. inputsTxBodyL <> Set.singleton feeTxIn
  resolvedInputs <- traverse resolveInput (toList newInputs)

  -- Ensure we have at least the minimum amount of ada. NOTE: setMinCoinTxOut
  -- would invalidate most Hydra protocol transactions.
  let txOuts = body ^. outputsTxBodyL <&> ensureMinCoinTxOut pparams

  let utxo = lookupUTxO <> walletUTxO
      ledgerUTxO = Ledger.UTxO utxo

  -- First, adjust redeemer indices for the fee input (keeping original execution units)
  let redeemersWithAdjustedIndices =
        adjustRedeemerIndices (body ^. inputsTxBodyL) newInputs (wits ^. rdmrsTxWitsL)

  -- Build a transaction with the fee input and change output included for cost
  -- estimation. We use feeTxOut as a placeholder for the change output since
  -- the script context (number of outputs, addresses) affects execution costs.
  let txForEstimation =
        partialTx
          & bodyTxL . inputsTxBodyL .~ newInputs
          & bodyTxL . outputsTxBodyL .~ (txOuts |> feeTxOut)
          & witsTxL . rdmrsTxWitsL .~ redeemersWithAdjustedIndices

  -- Estimate script costs on the transaction WITH the fee input already added
  adjustedRedeemers <- estimateScriptsCost pparams systemStart epochInfo utxo txForEstimation

  -- Compute the script integrity hash exactly like the ledger's UTXOW rule:
  -- only scripts the transaction actually needs contribute their language
  -- view, so a reference script merely carried by a reference input is
  -- ignored. NOTE: mkScriptIntegrity reads redeemers and datums off the given
  -- transaction, so it must see the adjusted redeemers (with estimated
  -- ExUnits), not the estimation placeholders.
  -- Since cardano-ledger-alonzo 1.16, mkScriptIntegrity takes the languages
  -- explicitly; the caller performs the script filtering it used to do.
  let txWithAdjustedRedeemers = txForEstimation & witsTxL . rdmrsTxWitsL .~ adjustedRedeemers
      ScriptsProvided scriptsProvided = getScriptsProvided ledgerUTxO txWithAdjustedRedeemers
      scriptsNeeded = getScriptsHashesNeeded $ getScriptsNeeded ledgerUTxO (txWithAdjustedRedeemers ^. bodyTxL)
      scriptsUsed = Map.elems $ Map.restrictKeys scriptsProvided scriptsNeeded
      languagesUsed = Set.fromList $ plutusScriptLanguage <$> mapMaybe toPlutusScript scriptsUsed
      scriptIntegrityHash =
        hashScriptIntegrity
          <$> mkScriptIntegrity pparams txWithAdjustedRedeemers languagesUsed
  let
    unbalancedBody =
      body
        & inputsTxBodyL .~ newInputs
        & outputsTxBodyL .~ txOuts
        & collateralInputsTxBodyL .~ Set.singleton feeTxIn
        & scriptIntegrityHashTxBodyL .~ scriptIntegrityHash
    unbalancedTx =
      partialTx
        & bodyTxL .~ unbalancedBody
        & witsTxL . rdmrsTxWitsL .~ adjustedRedeemers

  -- Compute fee using a body with selected txOut to pay fees (= full change)
  -- Hydra transactions do not register stake pools.
  let fee = calcMinFeeTx ledgerUTxO pparams def costingTx 0
      costingTx =
        unbalancedTx
          & bodyTxL . outputsTxBodyL %~ (|> feeTxOut)
          & bodyTxL . feeTxBodyL .~ Coin 10_000_000

  -- Balance tx with a change output and computed fee
  change <-
    first ErrNotEnoughFunds $
      mkChange
        feeTxOut
        resolvedInputs
        (toList txOuts)
        fee
  pure $
    unbalancedTx
      & bodyTxL . outputsTxBodyL %~ (|> change)
      & bodyTxL . feeTxBodyL .~ fee
 where
  findUTxOToPayFees :: Map TxIn (Ledger.TxOut era) -> Either ErrCoverFee (TxIn, Ledger.TxOut era)
  findUTxOToPayFees utxo = case findFuelUTxO utxo of
    Nothing ->
      Left ErrNoFuelUTxOFound
    Just (i, o) ->
      Right (i, o)

  resolveInput i = do
    case Map.lookup i (lookupUTxO <> walletUTxO) of
      Nothing -> Left $ ErrUnknownInput i
      Just o -> Right o

  mkChange :: Ledger.TxOut era -> [Ledger.TxOut era] -> [Ledger.TxOut era] -> Coin -> Either ChangeError (Ledger.TxOut era)
  mkChange feeTxOut resolvedInputs otherOutputs fee
    | totalIn <= totalOut =
        insufficientFunds
    | changeOut < getMinCoinTxOut pparams changeOutput =
        insufficientFunds
    | otherwise =
        Right changeOutput
   where
    totalOut = foldMap (view coinTxOutL) otherOutputs <> fee
    totalIn = foldMap (view coinTxOutL) resolvedInputs
    changeOut = totalIn <> invert totalOut
    changeOutput = feeTxOut & coinTxOutL .~ changeOut
    insufficientFunds =
      Left $
        ChangeError
          { inputBalance = totalIn
          , outputBalance = totalOut
          }

  -- Adjust redeemer indices when inputs change. When a fee input is added,
  -- it may shift the position of existing inputs in the sorted order, which
  -- requires updating spending purpose indices accordingly.
  adjustRedeemerIndices ::
    Set TxIn ->
    Set TxIn ->
    Redeemers era ->
    Redeemers era
  adjustRedeemerIndices initialInputs finalInputs (Redeemers redeemers) =
    Redeemers $ Map.mapKeys adjustPurpose redeemers
   where
    sortedInitialInputs = sort $ toList initialInputs
    sortedFinalInputs = sort $ toList finalInputs

    -- Map from TxIn to its index in the final sorted inputs
    finalInputIndex :: Map TxIn Word32
    finalInputIndex = Map.fromList $ zip sortedFinalInputs [0 ..]

    -- Map from original index to TxIn
    initialIndexToTxIn :: Map Word32 TxIn
    initialIndexToTxIn = Map.fromList $ zip [0 ..] sortedInitialInputs

    adjustPurpose :: PlutusPurpose AsIx era -> PlutusPurpose AsIx era
    adjustPurpose purpose@(SpendingPurpose (AsIx idx)) =
      -- Get the TxIn that was at this index in the original sorted inputs,
      -- then find its new index in the final sorted inputs
      fromMaybe purpose $ do
        txIn <- Map.lookup idx initialIndexToTxIn
        newIdx <- Map.lookup txIn finalInputIndex
        pure $ SpendingPurpose (AsIx newIdx)
    adjustPurpose other = other

-- | Select ada-only fuel because the fee input also serves as collateral and
-- we do not construct a collateral return. Init uses the same selection for
-- its seed so that balancing does not consume a separate token-bearing input.
findFuelUTxO :: Ledger.EraTxOut era => Map TxIn (Ledger.TxOut era) -> Maybe (TxIn, Ledger.TxOut era)
findFuelUTxO = findLargestUTxO . Map.filter (isAdaOnly . view Ledger.valueTxOutL)

findLargestUTxO :: Ledger.EraTxOut era => Map TxIn (Ledger.TxOut era) -> Maybe (TxIn, Ledger.TxOut era)
findLargestUTxO utxo =
  listToMaybe
    . List.sortOn (Down . view coinTxOutL . snd)
    $ Map.toList utxo

-- | Estimate cost of script executions on the transaction. This is only an
-- estimates because the transaction isn't sealed at this point and adding new
-- elements to it like change outputs or script integrity hash may increase that
-- cost a little.
estimateScriptsCost ::
  forall era.
  ( AlonzoEraTx era
  , Ledger.ApplyTx era
  , EraPlutusContext era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  , AlonzoEraUTxO era
  , Inject (AlonzoContextError era) (ContextError era)
  ) =>
  -- | Protocol parameters
  Core.PParams era ->
  -- | Start of the blockchain, for converting slots to UTC times
  SystemStart ->
  -- | Information about epoch sizes, for converting slots to UTC times
  EpochInfo (Either Text) ->
  -- | A UTXO needed to resolve inputs
  Map TxIn (Ledger.TxOut era) ->
  -- | The pre-constructed transaction
  Ledger.Tx TopTx era ->
  Either ErrCoverFee (Redeemers era)
estimateScriptsCost pparams systemStart epochInfo utxo tx = do
  costs <- Map.traverseWithKey convertResult result
  Redeemers
    <$> Map.traverseWithKey
      (\ptr (datum, _) -> (datum,) <$> maybe (Left $ ErrMissingExecutionUnits $ Text.pack $ show ptr) Right (Map.lookup ptr costs))
      redeemers
 where
  Redeemers redeemers = tx ^. witsTxL . rdmrsTxWitsL

  result ::
    Map
      (PlutusPurpose AsIx era)
      (Either (TransactionScriptFailure era) ExUnits)
  result =
    evalTxExUnits
      pparams
      tx
      (Ledger.UTxO utxo)
      epochInfo
      systemStart

  convertResult :: PlutusPurpose AsIx era -> Either (TransactionScriptFailure era) ExUnits -> Either ErrCoverFee ExUnits
  convertResult ptr = \case
    Right exUnits -> Right exUnits
    Left failure ->
      case failure of
        -- Missing script witness - provide helpful error message
        MissingScript _ scriptHash ->
          Left $
            ErrMissingScript
              { scriptHash = Text.pack $ show scriptHash
              , purpose = Text.pack $ show ptr
              }
        -- Any other script execution failure
        _ ->
          Left $
            ErrScriptExecutionFailed
              { redeemerPointer = Text.pack $ show ptr
              , scriptFailure = Text.pack $ show failure
              }

--
-- Logs
--

data TinyWalletLog
  = BeginInitialize
  | EndInitialize {initialUTxO :: Api.UTxO, tip :: ChainPoint}
  | BeginUpdate {point :: ChainPoint}
  | EndUpdate {newUTxO :: Api.UTxO}
  | SkipUpdate {point :: ChainPoint}
  deriving stock (Eq, Generic, Show)

deriving anyclass instance ToJSON TinyWalletLog
