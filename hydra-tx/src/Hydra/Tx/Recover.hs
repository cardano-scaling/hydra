module Hydra.Tx.Recover where

import Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import Hydra.Cardano.Api

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Hydra.Contract.Commit qualified as Commit
import Hydra.Contract.Deposit qualified as Deposit
import Hydra.Contract.Head qualified as Head
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Plutus (depositValidatorScript)
import Hydra.Tx (HeadId, mkHeadId)
import Hydra.Tx.Utils (mkHydraHeadV2TxName)

-- | Builds a recover transaction to recover locked funds from the v_deposit script.
recoverTx ::
  (Exp.IsEra era, IsShelleyBasedEra era) =>
  -- | Deposit input
  TxId ->
  -- | Deposited UTxO to recover
  UTxO ->
  -- | Lower bound slot number
  SlotNo ->
  Api.Tx era
recoverTx depositTxId deposited lowerBoundSlot =
  Builder.buildPartialTransaction $
    Exp.defaultTxBodyContent
      & Builder.addInputs recoverInputs
      & Builder.addOutputs depositOutputs
      & Exp.setTxValidityLowerBound lowerBoundSlot
      & Exp.setTxMetadata (mkHydraHeadV2TxName "RecoverTx")
 where
  recoverInputs = (,depositWitness) <$> [TxIn depositTxId (TxIx 0)]

  redeemer = toScriptData $ Deposit.redeemer $ Deposit.Recover $ fromIntegral $ length depositOutputs

  depositWitness =
    Builder.spendingWitness (PScript depositValidatorScript) redeemer

  depositOutputs =
    Builder.fromHeadOutput <$> UTxO.txOutputs deposited

data RecoverObservation = RecoverObservation
  { headId :: HeadId
  , recoveredTxId :: TxId
  , recoveredUTxO :: UTxO
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

observeRecoverTx ::
  NetworkId ->
  UTxO ->
  Tx ->
  Maybe RecoverObservation
observeRecoverTx networkId utxo tx = do
  let inputUTxO = resolveInputsUTxO utxo tx
  -- A recover never spends a head output; refuse to observe one if it does.
  -- Without this, a close, contest or decrement that also recovers an expired
  -- deposit is observed as a recover and the head transaction itself is missed.
  guard $ isNothing $ findTxOutByScript inputUTxO Head.validatorScript
  (depositIn@(TxIn depositTxId _), depositOut) <- findTxOutByScript inputUTxO depositValidatorScript
  -- Only the Recover redeemer identifies a recover; Claim belongs to increment.
  findRedeemerSpending tx depositIn >>= \case
    Deposit.Recover{} -> pure ()
    Deposit.Claim -> Nothing
  dat <- txOutScriptData $ fromCtxUTxOTxOut depositOut
  (headCurrencySymbol, _, onChainDeposits) <- fromScriptData dat :: Maybe Deposit.DepositDatum
  deposits <- do
    depositedUTxO <- traverse (Commit.deserializeCommit (toShelleyNetwork networkId)) onChainDeposits
    pure $ UTxO.fromList depositedUTxO
  headId <- fmap mkHeadId . fromPlutusCurrencySymbol $ headCurrencySymbol
  let depositOuts = fromCtxUTxOTxOut . snd <$> UTxO.toList deposits
  -- NOTE: All deposit outputs need to be present in the recover tx outputs but
  -- the two lists of outputs are not necesarilly the same.
  if all (`elem` txOuts' tx) depositOuts
    then
      pure
        ( RecoverObservation
            { headId
            , recoveredTxId = depositTxId
            , recoveredUTxO = deposits
            }
        )
    else Nothing
