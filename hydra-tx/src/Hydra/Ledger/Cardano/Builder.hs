-- | Utilities to building transactions on top of the cardano-api.
module Hydra.Ledger.Cardano.Builder where

import Hydra.Cardano.Api
import Hydra.Prelude

import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.AnyScriptWitness qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger
import Control.Lens ((.~))
import Data.Map.Strict qualified as Map

-- | Errors detected before or during Experimental construction.
data TransactionConstructionError
  = InvalidTransactionBody TxBodyError
  | ExperimentalConstructionError Exp.MakeUnsignedTxError
  deriving stock (Show)

-- | Construct a transaction, rejecting unsupported reference scripts before
-- converting outputs to their ledger representation.
makeTransaction :: [TxOut CtxTx] -> Exp.TxBodyContent LedgerEra -> Either TransactionConstructionError Tx
makeTransaction outputs content = do
  first (InvalidTransactionBody . TxBodyOutputError) $ validateReferenceScripts outputs
  let protocolParams = Exp.txProtocolParams content
      prepared =
        addOutputs outputs content
          & Exp.setTxProtocolParams (fromMaybe (Ledger.emptyPParams @LedgerEra) protocolParams)
  Exp.UnsignedTx tx <- first ExperimentalConstructionError $ Exp.makeUnsignedTx Exp.ConwayEra prepared
  -- Like partial Head transactions, parameter-free construction retains datums
  -- but leaves the integrity hash for the caller to supply when needed.
  pure $ fromLedgerTx $ case protocolParams of
    Nothing -> tx & Ledger.bodyTxL . Ledger.scriptIntegrityHashTxBodyL .~ Ledger.SNothing
    Just _ -> tx

-- | Construct an incomplete Head transaction for the wallet to balance.
-- The wallet supplies execution budgets and the real script integrity hash.
-- Experimental requires parameters even for this intermediate transaction;
-- empty parameters are used only while assembling witnesses, and their hash
-- is discarded before the transaction leaves this function.
buildPartialTransaction :: HasCallStack => Exp.TxBodyContent LedgerEra -> Tx
buildPartialTransaction content =
  case Exp.makeUnsignedTx Exp.ConwayEra (Exp.setTxProtocolParams (Ledger.emptyPParams @LedgerEra) content) of
    Left err -> error $ "buildPartialTransaction: " <> show err
    Right (Exp.UnsignedTx tx) ->
      fromLedgerTx $ tx & Ledger.bodyTxL . Ledger.scriptIntegrityHashTxBodyL .~ Ledger.SNothing

-- | Append spending inputs, retaining their script witnesses and redeemers.
addInputs :: HasCallStack => TxIns BuildTx -> Exp.TxBodyContent LedgerEra -> Exp.TxBodyContent LedgerEra
addInputs inputs content =
  case Exp.legacyWitnessConversion AlonzoEraOnwardsConway [(Exp.WitTxIn i, w) | (i, w) <- inputs] of
    Left err -> error $ "addInputs: " <> show err
    Right witnesses ->
      Exp.setTxIns (Exp.txIns content <> [(i, w) | (Exp.WitTxIn i, w) <- witnesses]) content

addKeyInputs :: [TxIn] -> Exp.TxBodyContent LedgerEra -> Exp.TxBodyContent LedgerEra
addKeyInputs inputs content =
  Exp.setTxIns (Exp.txIns content <> [(i, Exp.AnyKeyWitnessPlaceholder) | i <- inputs]) content

-- | Append outputs and retain supplemental datums in the witness set.
addOutputs :: [TxOut CtxTx] -> Exp.TxBodyContent LedgerEra -> Exp.TxBodyContent LedgerEra
addOutputs outputs content =
  case validateReferenceScripts outputs of
    Left err -> error $ "addOutputs: " <> show err
    Right () ->
      content
        & Exp.setTxOuts (Exp.txOuts content <> (Exp.TxOut . toLedgerTxOut . toCtxUTxOTxOut <$> outputs))
        & Exp.setTxSupplementalDatums (Exp.txSupplementalDatums content <> supplemental)
 where
  supplemental = Map.fromList [(Ledger.hashData d, d) | TxOut _ _ (TxOutSupplementalDatum datum) _ <- outputs, let d = toLedgerData datum]

mintAssets :: (HasCallStack, ToScriptData redeemer) => PlutusScript -> redeemer -> PolicyAssets -> Exp.TxBodyContent LedgerEra -> Exp.TxBodyContent LedgerEra
mintAssets script redeemer assets content =
  either (error . show) id $ mintAssetsWithPolicy (PolicyId $ hashScript $ PlutusScript script) script redeemer assets content

-- | Attach a minting witness to a policy in a requested output bundle.
mintAssetsWithPolicy :: (HasCallStack, ToScriptData redeemer) => PolicyId -> PlutusScript -> redeemer -> PolicyAssets -> Exp.TxBodyContent LedgerEra -> Either TxBodyError (Exp.TxBodyContent LedgerEra)
mintAssetsWithPolicy policyId script redeemer assets content =
  case Exp.legacyWitnessConversion AlonzoEraOnwardsConway [(Exp.WitMint policyId assets, BuildTxWith $ ScriptWitness ScriptWitnessForMinting witness)] of
    Right [(_, Exp.AnyPlutusScriptWitness plutusWitness)] ->
      let Exp.TxMintValue existing = Exp.txMintValue content
          minted = Map.singleton policyId (assets, Exp.AnyScriptWitnessPlutus plutusWitness)
       in Right $ Exp.setTxMintValue (Exp.TxMintValue $ Map.unionWith (\(new, w) (old, _) -> (new <> old, w)) minted existing) content
    Left err -> Left $ TxBodyPlutusScriptDecodeError err
    Right _ -> error "mintAssets: expected a Plutus minting witness"
 where
  witness = mkScriptWitness script NoScriptDatumForMint (toScriptData redeemer)

burnAssets :: (HasCallStack, ToScriptData redeemer) => PlutusScript -> redeemer -> PolicyAssets -> Exp.TxBodyContent LedgerEra -> Exp.TxBodyContent LedgerEra
burnAssets script redeemer (PolicyAssets assets) =
  mintAssets script redeemer (PolicyAssets $ negate <$> assets)

-- | Append reward withdrawals and their script witnesses.
addWithdrawals :: HasCallStack => [(StakeAddress, Coin, BuildTxWith BuildTx (Witness WitCtxStake))] -> Exp.TxBodyContent LedgerEra -> Exp.TxBodyContent LedgerEra
addWithdrawals withdrawals content =
  case Exp.legacyWitnessConversion AlonzoEraOnwardsConway [(Exp.WitWithdrawal address amount, witness) | (address, amount, witness) <- withdrawals] of
    Left err -> error $ "addWithdrawals: " <> show err
    Right witnesses ->
      let Exp.TxWithdrawals existing = Exp.txWithdrawals content
       in Exp.setTxWithdrawals (Exp.TxWithdrawals $ existing <> [(address, amount, witness) | (Exp.WitWithdrawal address amount, witness) <- witnesses]) content

-- | Reject unsupported reference scripts before ledger conversion can drop them.
validateReferenceScripts :: [TxOut CtxTx] -> Either TxOutputError ()
validateReferenceScripts = traverse_ $ \case
  TxOut _ _ _ (ReferenceScript script) ->
    when (isNothing $ toScriptInEra (shelleyBasedEra @Era) script) $
      Left $
        TxOutputReferenceScriptLanguageNotSupportedInEra script (anyCardanoEra $ cardanoEra @Era)
  _ -> pure ()
