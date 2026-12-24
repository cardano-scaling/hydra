-- | Build L1 transactions with the Experimental Cardano API.
module Hydra.Ledger.Cardano.Builder (
  TransactionConstructionError (..),
  makeTransaction,
  buildPartialTransaction,
  spendingWitness,
  fromHeadOutput,
  addInputs,
  addKeyInputs,
  addOutputs,
  mintAssets,
  mintAssetsWithPolicy,
  burnAssets,
  addWithdrawals,
  validateReferenceScripts,
) where

import Hydra.Cardano.Api
import Hydra.Prelude

import Cardano.Api qualified as Api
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
makeTransaction ::
  forall era.
  Exp.IsEra era =>
  [Api.TxOut CtxTx era] ->
  Exp.TxBodyContent (Exp.LedgerEra era) ->
  Either TransactionConstructionError (Api.Tx era)
makeTransaction outputs content =
  Exp.obtainCommonConstraints (Exp.useEra @era) $ do
    first (InvalidTransactionBody . TxBodyOutputError) $ validateReferenceScripts outputs
    constructTransaction (Exp.txProtocolParams content) (appendOutputs outputs content)

-- | Construct an incomplete Head transaction for the wallet to balance.
-- The wallet supplies execution budgets and the real script integrity hash.
buildPartialTransaction ::
  forall era.
  (HasCallStack, Exp.IsEra era) =>
  Exp.TxBodyContent (ShelleyLedgerEra era) ->
  Api.Tx era
buildPartialTransaction content =
  Exp.obtainCommonConstraints (Exp.useEra @era) $
    either (error . ("buildPartialTransaction: " <>) . show) id $
      constructTransaction Nothing content

-- | Experimental needs parameters even when assembling a partial transaction.
-- Keep its datums but discard the hash computed with placeholder parameters.
constructTransaction ::
  forall era.
  Exp.IsEra era =>
  Maybe (PParams (Exp.LedgerEra era)) ->
  Exp.TxBodyContent (Exp.LedgerEra era) ->
  Either TransactionConstructionError (Api.Tx era)
constructTransaction params content =
  Exp.obtainCommonConstraints era $ do
    let prepared = Exp.setTxProtocolParams (fromMaybe Ledger.emptyPParams params) content
    Exp.UnsignedTx tx <- first ExperimentalConstructionError $ Exp.makeUnsignedTx era prepared
    pure $ fromLedgerTx $ case params of
      Nothing -> tx & Ledger.bodyTxL . Ledger.scriptIntegrityHashTxBodyL .~ Ledger.SNothing
      Just _ -> tx
 where
  era = Exp.useEra @era

-- | Pay out a validated Conway Head output in the current L1 era.
-- As in 'addOutputs', reject unsupported reference scripts before ledger
-- conversion can silently drop them.
fromHeadOutput :: forall era. Exp.IsEra era => TxOut CtxUTxO -> Api.TxOut CtxTx era
fromHeadOutput out = case Exp.useEra @era of
  Exp.ConwayEra -> fromCtxUTxOTxOut out
  Exp.DijkstraEra ->
    case validateReferenceScripts [fromCtxUTxOTxOut out] of
      Left err -> error $ "fromHeadOutput: " <> show err
      Right () -> fromLedgerTxOut $ Ledger.upgradeTxOut $ toLedgerTxOut out

plutusV3 :: forall era. Exp.IsEra era => ScriptLanguageInEra PlutusScriptV3 era
plutusV3 = case Exp.useEra @era of
  Exp.ConwayEra -> PlutusScriptV3InConway
  Exp.DijkstraEra -> PlutusScriptV3InDijkstra

-- | Spend a Hydra output with an inline datum. The wallet fills in the budget.
spendingWitness ::
  Exp.IsEra era =>
  Api.PlutusScriptOrReferenceInput PlutusScriptV3 ->
  ScriptRedeemer ->
  BuildTxWith BuildTx (Api.Witness WitCtxTxIn era)
spendingWitness script redeemer =
  BuildTxWith $
    Api.ScriptWitness ScriptWitnessForSpending $
      Api.PlutusScriptWitness plutusV3 PlutusScriptV3 script InlineScriptDatum redeemer (ExecutionUnits 0 0)

-- | Append spending inputs, retaining their script witnesses and redeemers.
addInputs ::
  forall era.
  (HasCallStack, Exp.IsEra era) =>
  [(TxIn, BuildTxWith BuildTx (Api.Witness WitCtxTxIn era))] ->
  Exp.TxBodyContent (ShelleyLedgerEra era) ->
  Exp.TxBodyContent (ShelleyLedgerEra era)
addInputs inputs content =
  Exp.obtainCommonConstraints era $
    case Exp.legacyWitnessConversion (convert era) [(Exp.WitTxIn i, w) | (i, w) <- inputs] of
      Left err -> error $ "addInputs: " <> show err
      Right witnesses ->
        Exp.setTxIns (Exp.txIns content <> [(i, w) | (Exp.WitTxIn i, w) <- witnesses]) content
 where
  era = Exp.useEra @era

-- | Append inputs that require payment key witnesses.
addKeyInputs :: [TxIn] -> Exp.TxBodyContent era -> Exp.TxBodyContent era
addKeyInputs inputs content =
  Exp.setTxIns (Exp.txIns content <> [(i, Exp.AnyKeyWitnessPlaceholder) | i <- inputs]) content

-- | Append outputs and retain supplemental datums in the witness set.
addOutputs ::
  IsShelleyBasedEra era =>
  [Api.TxOut CtxTx era] ->
  Exp.TxBodyContent (ShelleyLedgerEra era) ->
  Exp.TxBodyContent (ShelleyLedgerEra era)
addOutputs outputs content =
  case validateReferenceScripts outputs of
    Left err -> error $ "addOutputs: " <> show err
    Right () -> appendOutputs outputs content

-- | Append outputs after checking their reference scripts.
appendOutputs ::
  forall era.
  IsShelleyBasedEra era =>
  [Api.TxOut CtxTx era] ->
  Exp.TxBodyContent (ShelleyLedgerEra era) ->
  Exp.TxBodyContent (ShelleyLedgerEra era)
appendOutputs outputs content =
  shelleyBasedEraConstraints (shelleyBasedEra @era) $
    content
      & Exp.setTxOuts (Exp.txOuts content <> (Exp.TxOut . toLedgerTxOut . toCtxUTxOTxOut <$> outputs))
      & Exp.setTxSupplementalDatums (Exp.txSupplementalDatums content <> Map.fromList [(Ledger.hashData d, d) | datum <- supplemental, let d = toLedgerData datum])
 where
  supplemental = [datum | Api.TxOut _ _ (Api.TxOutSupplementalDatum _ datum) _ <- outputs]

-- | Mint assets under the supplied Plutus V3 policy.
mintAssets ::
  forall era redeemer.
  (HasCallStack, Exp.IsEra era, ToScriptData redeemer) =>
  PlutusScript ->
  redeemer ->
  PolicyAssets ->
  Exp.TxBodyContent (ShelleyLedgerEra era) ->
  Exp.TxBodyContent (ShelleyLedgerEra era)
mintAssets script redeemer assets content =
  either (error . show) id $ mintAssetsWithPolicy (PolicyId $ hashScript $ PlutusScript script) script redeemer assets content

-- | Attach a minting witness to a policy in a requested output bundle.
mintAssetsWithPolicy ::
  forall era redeemer.
  (HasCallStack, Exp.IsEra era, ToScriptData redeemer) =>
  PolicyId ->
  PlutusScript ->
  redeemer ->
  PolicyAssets ->
  Exp.TxBodyContent (ShelleyLedgerEra era) ->
  Either TxBodyError (Exp.TxBodyContent (ShelleyLedgerEra era))
mintAssetsWithPolicy policyId script redeemer assets content =
  Exp.obtainCommonConstraints era $
    case Exp.legacyWitnessConversion (convert era) [(Exp.WitMint policyId assets, BuildTxWith $ Api.ScriptWitness ScriptWitnessForMinting witness)] of
      Right [(_, Exp.AnyPlutusScriptWitness plutusWitness)] ->
        let Exp.TxMintValue existing = Exp.txMintValue content
            minted = Map.singleton policyId (assets, Exp.AnyScriptWitnessPlutus plutusWitness)
         in Right $ Exp.setTxMintValue (Exp.TxMintValue $ Map.unionWith (\(new, w) (old, _) -> (new <> old, w)) minted existing) content
      Left err -> Left $ TxBodyPlutusScriptDecodeError err
      Right _ -> error "mintAssets: expected a Plutus minting witness"
 where
  era = Exp.useEra @era
  witness = Api.PlutusScriptWitness (plutusV3 @era) PlutusScriptV3 (PScript script) NoScriptDatumForMint (toScriptData redeemer) (ExecutionUnits 0 0)

-- | Burn assets under the supplied Plutus V3 policy.
burnAssets ::
  forall era redeemer.
  (HasCallStack, Exp.IsEra era, ToScriptData redeemer) =>
  PlutusScript ->
  redeemer ->
  PolicyAssets ->
  Exp.TxBodyContent (ShelleyLedgerEra era) ->
  Exp.TxBodyContent (ShelleyLedgerEra era)
burnAssets script redeemer (PolicyAssets assets) =
  mintAssets script redeemer (PolicyAssets $ negate <$> assets)

-- | Append reward withdrawals and their script witnesses.
addWithdrawals ::
  forall era.
  (HasCallStack, Exp.IsEra era) =>
  [(StakeAddress, Coin, BuildTxWith BuildTx (Api.Witness WitCtxStake era))] ->
  Exp.TxBodyContent (ShelleyLedgerEra era) ->
  Exp.TxBodyContent (ShelleyLedgerEra era)
addWithdrawals withdrawals content =
  Exp.obtainCommonConstraints era $
    case Exp.legacyWitnessConversion (convert era) [(Exp.WitWithdrawal address amount, witness) | (address, amount, witness) <- withdrawals] of
      Left err -> error $ "addWithdrawals: " <> show err
      Right witnesses ->
        let Exp.TxWithdrawals existing = Exp.txWithdrawals content
         in Exp.setTxWithdrawals (Exp.TxWithdrawals $ existing <> [(address, amount, witness) | (Exp.WitWithdrawal address amount, witness) <- witnesses]) content
 where
  era = Exp.useEra @era

-- | Reject unsupported reference scripts before ledger conversion can drop them.
validateReferenceScripts :: forall era. IsShelleyBasedEra era => [Api.TxOut CtxTx era] -> Either TxOutputError ()
validateReferenceScripts = traverse_ $ \case
  Api.TxOut _ _ _ (Api.ReferenceScript _ script) ->
    when (isNothing $ toScriptInEra (shelleyBasedEra @era) script) $
      Left $
        TxOutputReferenceScriptLanguageNotSupportedInEra script (anyCardanoEra $ cardanoEra @era)
  Api.TxOut _ _ _ Api.ReferenceScriptNone -> pure ()
