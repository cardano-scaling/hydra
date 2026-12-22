module Hydra.Chain.Backend where

import Hydra.Prelude

import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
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

class ChainBackend m where
  queryGenesisParameters :: m (GenesisParameters ShelleyEra)
  queryScriptRegistry :: [TxId] -> m ScriptRegistry
  queryNetworkId :: m NetworkId
  queryTip :: m ChainPoint
  queryUTxO :: [Address ShelleyAddr] -> m UTxO
  queryUTxOByTxIn :: [TxIn] -> m UTxO
  queryEraHistory :: CardanoClient.QueryPoint -> m EraHistory
  querySystemStart :: CardanoClient.QueryPoint -> m SystemStart
  queryProtocolParameters :: CardanoClient.QueryPoint -> m (PParams LedgerEra)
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
data BuiltTransaction = BuiltTransaction
  { builtTransaction :: Tx
  , changeUTxO :: UTxO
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
  Either BuildTransactionError BuiltTransaction
buildTransactionWithChange pparams systemStart eraHistory stakePools changeAddress utxoToSpend outs minting = do
  first (BuildTransactionBodyError . TxBodyOutputError) $ Builder.validateReferenceScripts outs
  body <- first BuildTransactionBodyError $ withMinting bodyContent
  buildTransactionWithBodyAndChange pparams systemStart eraHistory stakePools changeAddress body utxoToSpend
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
      & Exp.setTxProtocolParams pparams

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
  builtTransaction <$> buildTransactionWithBodyAndChange pparams systemStart eraHistory stakePools changeAddress body utxoToSpend

buildTransactionWithBodyAndChange ::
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
  Either BuildTransactionError BuiltTransaction
buildTransactionWithBodyAndChange pparams systemStart eraHistory stakePools changeAddress body utxoToSpend = do
  (Exp.UnsignedTx tx, balanced) <-
    first BuildTransactionBalanceError $
      Exp.makeTransactionBodyAutoBalance @Era
        systemStart
        (toLedgerEpochInfo eraHistory)
        pparams
        stakePools
        mempty
        (toLedgerUTxO shelleyBasedEra utxoToSpend)
        body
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
