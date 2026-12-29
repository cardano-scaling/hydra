module Hydra.Chain.Backend where

import Hydra.Prelude

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api qualified as Ledger
import Control.Monad (foldM)
import Data.Map.Strict qualified as Map
import Hydra.Cardano.Api
import Hydra.Chain.CardanoClient qualified as CardanoClient
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Tx (ScriptRegistry)

-- | Failures from witness conversion and Experimental transaction balancing.
data BuildTransactionError
  = BuildTransactionBodyError TxBodyError
  | BuildTransactionBalanceError (Exp.TxBodyErrorAutoBalance LedgerEra)
  deriving stock (Show)

instance Error BuildTransactionError where
  prettyError = \case
    BuildTransactionBodyError err -> prettyError err
    BuildTransactionBalanceError err -> prettyError err

blockfrostProjectPath :: FilePath
blockfrostProjectPath = "blockfrost-project.txt"

-- | Parameters obtained in one acquisition of the L1 state. The Head ledger
-- continues to use Conway even when the node posts transactions on Dijkstra.
data L1Parameters
  = ConwayParameters (PParams LedgerEra)
  | DijkstraParameters (PParams Ledger.DijkstraEra)
  deriving stock (Eq, Show)

class ChainBackend m where
  queryGenesisParameters :: m (GenesisParameters ShelleyEra)
  queryScriptRegistry :: [TxId] -> m ScriptRegistry
  queryNetworkId :: m NetworkId
  queryTip :: m ChainPoint

  -- | Read the current wallet balance and its chain point.
  queryWalletUTxO :: Monad m => Address ShelleyAddr -> m (ChainPoint, UTxO)
  queryWalletUTxO address = (,) <$> queryTip <*> queryUTxO [address]

  queryUTxO :: [Address ShelleyAddr] -> m UTxO
  queryUTxOByTxIn :: [TxIn] -> m UTxO
  queryEraHistory :: CardanoClient.QueryPoint -> m EraHistory
  querySystemStart :: CardanoClient.QueryPoint -> m SystemStart
  queryProtocolParameters :: CardanoClient.QueryPoint -> m (PParams LedgerEra)
  queryPostingParameters :: Monad m => m L1Parameters
  queryPostingParameters = ConwayParameters <$> queryProtocolParameters CardanoClient.QueryTip

  queryStakePools :: CardanoClient.QueryPoint -> m (Set PoolId)
  queryUTxOFor :: CardanoClient.QueryPoint -> VerificationKey PaymentKey -> m UTxO
  submitTransaction :: Tx -> m ()
  awaitTransaction :: Tx -> VerificationKey PaymentKey -> m UTxO
  getBlockTime :: m NominalDiffTime

buildTransaction ::
  ChainBackend m =>
  MonadIO m =>
  -- | Change address to send
  AddressInEra ->
  -- | Unspent transaction outputs to spend.
  UTxO ->
  -- | Outputs to create.
  [TxOut CtxTx] ->
  m (Either BuildTransactionError Tx)
buildTransaction changeAddress utxoToSpend outs = do
  pparams <- queryProtocolParameters CardanoClient.QueryTip
  buildTransactionWithPParams pparams changeAddress utxoToSpend outs Nothing

buildTransactionWithMintingScript ::
  ChainBackend m =>
  MonadIO m =>
  -- | Change address to send
  AddressInEra ->
  -- | Unspent transaction outputs to spend.
  UTxO ->
  -- | Outputs to create.
  [TxOut CtxTx] ->
  -- | Optional minting script and its collateral inputs.
  Maybe (PlutusScript, [TxIn]) ->
  m (Either BuildTransactionError Tx)
buildTransactionWithMintingScript changeAddress utxoToSpend outs minting = do
  pparams <- queryProtocolParameters CardanoClient.QueryTip
  buildTransactionWithPParams pparams changeAddress utxoToSpend outs minting

-- | Construct a simple payment consuming some inputs and producing some
-- outputs (no certificates or withdrawals involved).
--
-- On success, the returned transaction is fully balanced. On error, return
-- `TxBodyErrorAutoBalance`.
buildTransactionWithPParams ::
  ChainBackend m =>
  MonadIO m =>
  -- | Protocol parameters
  PParams LedgerEra ->
  -- | Change address to send
  AddressInEra ->
  -- | Unspent transaction outputs to spend.
  UTxO ->
  -- | Outputs to create.
  [TxOut CtxTx] ->
  -- | Optional minting script and its collateral inputs.
  Maybe (PlutusScript, [TxIn]) ->
  m (Either BuildTransactionError Tx)
buildTransactionWithPParams pparams changeAddress utxoToSpend outs minting = do
  systemStart <- querySystemStart CardanoClient.QueryTip
  eraHistory <- queryEraHistory CardanoClient.QueryTip
  stakePools <- queryStakePools CardanoClient.QueryTip
  pure $ buildTransactionWithPParams' pparams systemStart eraHistory stakePools changeAddress utxoToSpend outs minting

-- | Mint the non-ADA assets in the outputs when a minting script is supplied.
-- The script and its collateral are used only when those assets are non-empty.
buildTransactionWithPParams' ::
  -- | Protocol parameters
  PParams LedgerEra ->
  SystemStart ->
  EraHistory ->
  Set PoolId ->
  -- | Change address to send
  AddressInEra ->
  -- | Unspent transaction outputs to spend.
  UTxO ->
  -- | Outputs to create.
  [TxOut CtxTx] ->
  -- | Optional minting script and its collateral inputs.
  Maybe (PlutusScript, [TxIn]) ->
  Either BuildTransactionError Tx
buildTransactionWithPParams' pparams systemStart eraHistory stakePools changeAddress utxoToSpend outs minting =
  builtTransaction <$> buildTransactionWithChange pparams systemStart eraHistory stakePools changeAddress utxoToSpend outs minting

-- | The balancer retains the change output and its reference for subsequent spends.
data BuiltTransaction era = BuiltTransaction
  { builtTransaction :: Api.Tx era
  , changeUTxO :: UTxO.UTxO era
  }

buildTransactionWithChange ::
  -- | Protocol parameters
  PParams LedgerEra ->
  SystemStart ->
  EraHistory ->
  Set PoolId ->
  -- | Change address to send
  AddressInEra ->
  -- | Unspent transaction outputs to spend.
  UTxO ->
  -- | Outputs to create.
  [TxOut CtxTx] ->
  -- | Optional minting script and its collateral inputs.
  Maybe (PlutusScript, [TxIn]) ->
  Either BuildTransactionError (BuiltTransaction Era)
buildTransactionWithChange pparams systemStart eraHistory stakePools changeAddress utxoToSpend outs minting = do
  first (BuildTransactionBodyError . TxBodyOutputError) $ Builder.validateReferenceScripts outs
  body <- first BuildTransactionBodyError $ withMinting bodyContent
  first BuildTransactionBalanceError $ buildTransactionWithBodyAndChange pparams systemStart eraHistory stakePools changeAddress body utxoToSpend
 where
  assetsToMint = valueToPolicyAssets (foldMap txOutValue outs)
  withMinting :: Exp.TxBodyContent LedgerEra -> Either TxBodyError (Exp.TxBodyContent LedgerEra)
  withMinting body = case minting of
    Just (script, collateral)
      | not (Map.null assetsToMint) ->
          Exp.setTxInsCollateral collateral
            <$> foldM (\b (policy, assets) -> Builder.mintAssetsWithPolicy policy script () assets b) body (Map.toList assetsToMint)
    _ -> Right body

  bodyContent =
    Exp.defaultTxBodyContent
      & Builder.addKeyInputs (toList $ UTxO.inputSet utxoToSpend)
      & Builder.addOutputs outs

buildTransactionWithBody ::
  -- | Protocol parameters
  PParams LedgerEra ->
  -- | System start
  SystemStart ->
  -- | Change address to send
  EraHistory ->
  Set PoolId ->
  AddressInEra ->
  -- | Body
  Exp.TxBodyContent LedgerEra ->
  -- | Unspent transaction outputs to spend.
  UTxO ->
  Either BuildTransactionError Tx
buildTransactionWithBody pparams systemStart eraHistory stakePools changeAddress body utxoToSpend =
  first BuildTransactionBalanceError $
    builtTransaction <$> buildTransactionWithBodyAndChange pparams systemStart eraHistory stakePools changeAddress body utxoToSpend

-- | Balance a body and return its change in the same L1 era.
buildTransactionWithBodyAndChange ::
  forall era.
  Exp.IsEra era =>
  -- | Protocol parameters
  PParams (Exp.LedgerEra era) ->
  -- | System start
  SystemStart ->
  -- | Change address to send
  EraHistory ->
  Set PoolId ->
  Api.AddressInEra era ->
  -- | Body
  Exp.TxBodyContent (Exp.LedgerEra era) ->
  -- | Unspent transaction outputs to spend.
  UTxO.UTxO era ->
  Either (Exp.TxBodyErrorAutoBalance (Exp.LedgerEra era)) (BuiltTransaction era)
buildTransactionWithBodyAndChange pparams systemStart eraHistory stakePools changeAddress body utxoToSpend = Exp.obtainCommonConstraints (Exp.useEra @era) $ do
  (Exp.UnsignedTx tx, balanced) <-
    Exp.makeTransactionBodyAutoBalance @era
      systemStart
      (toLedgerEpochInfo eraHistory)
      pparams
      stakePools
      mempty
      (toLedgerUTxO shelleyBasedEra utxoToSpend)
      -- Use the same parameters for the script integrity hash and fees.
      (Exp.setTxProtocolParams pparams body)
      changeAddress
      Nothing
  let builtTransaction = fromLedgerTx tx
      -- The balancer appends non-empty change after the requested outputs.
      changeUTxO =
        UTxO.fromList
          [ (mkTxIn builtTransaction $ fromIntegral index, fromLedgerTxOut output)
          | (index, Exp.TxOut output) <- drop (length $ Exp.txOuts body) $ zip [0 :: Int ..] (Exp.txOuts balanced)
          ]
  pure BuiltTransaction{builtTransaction, changeUTxO}
