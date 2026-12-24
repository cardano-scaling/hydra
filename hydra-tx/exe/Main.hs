module Main where

import Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import Data.Aeson (eitherDecodeFileStrict)
import Hydra.Cardano.Api (Era, LedgerEra, PParams, TxIx (..), UTxO, textEnvelopeToJSON, toShelleyNetwork, pattern TxIn)
import Hydra.Tx (headIdToPolicyId)
import Hydra.Tx.BlueprintTx (mkSimpleBlueprintTx)
import Hydra.Tx.Deposit (decodeDepositDatum, depositTx)
import Hydra.Tx.Recover (recoverTx)
import Options (Command (..), DepositOptions (..), RecoverOptions (..), parseHydraCommand)

main :: IO ()
main =
  parseHydraCommand >>= \case
    Deposit DepositOptions{networkId, pparamsFilePath, headId, outFile, utxoFilePath, depositSlotNo, depositDeadline} ->
      eitherDecodeFileStrict pparamsFilePath >>= \case
        Left err -> die $ "failed to parse protocol parameters! " <> err
        Right (pparams :: PParams LedgerEra) ->
          eitherDecodeFileStrict utxoFilePath >>= \case
            Left err -> die $ "failed to parse provided UTXO file! " <> err
            Right (utxo :: UTxO) -> do
              policyId <- maybe (die "Head id must contain a Cardano policy id") pure (headIdToPolicyId headId)
              tx <-
                either (die . ("Unsupported deposit output: " <>) . show) pure $
                  depositTx networkId pparams policyId (mkSimpleBlueprintTx utxo) depositSlotNo depositDeadline Nothing
              writeFileLBS outFile $ textEnvelopeToJSON Nothing tx
              putStrLn $ "Wrote deposit transaction to " <> outFile
    Recover RecoverOptions{networkId, outFile, recoverTxId, utxoFilePath, recoverSlotNo} -> do
      -- XXX: Only requires network discriminator / not networkId
      let network = toShelleyNetwork networkId
      eitherDecodeFileStrict utxoFilePath >>= \case
        Left err -> die $ "failed to parse provided UTXO file! " <> err
        Right (utxo :: UTxO) -> do
          case UTxO.resolveTxIn (TxIn recoverTxId (TxIx 0)) utxo of
            Nothing -> die "failed to resolve deposited UTxO with provided TxIn"
            Just depositedTxOut -> do
              case decodeDepositDatum network depositedTxOut of
                Nothing -> die "Failed to decode deposit UTxO"
                Just (_, deposited, _) -> do
                  let recoverTransaction = recoverTx @Era recoverTxId deposited recoverSlotNo
                  writeFileLBS outFile $ textEnvelopeToJSON Nothing recoverTransaction
                  putStrLn $ "Wrote deposit transaction to " <> outFile
