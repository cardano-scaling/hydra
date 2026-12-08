module Hydra.Cardano.Api.PrettySpec where

import Cardano.Ledger.Api qualified as Ledger
import Control.Lens ((&), (.~))
import Data.ByteString.Short qualified as SBS
import Data.List (isInfixOf)
import Data.Sequence.Strict qualified as StrictSeq
import Hydra.Cardano.Api qualified as Api
import Hydra.Cardano.Api.Pretty (prettyDatumUtxo, renderTx)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  describe "prettyDatumUtxo" $ do
    it "renders supplemental datums" $
      prettyDatumUtxo supplementalDatum `shouldBe` "TxOutSupplementalDatum 42"

  describe "renderTx" $ do
    it "renders reference scripts on outputs" $ do
      rendered `shouldSatisfy` isInfixOf expectedReferenceScript
      rendered `shouldSatisfy` isInfixOf "ReferenceScriptNone"
 where
  supplementalDatum =
    Api.TxOutSupplementalDatum (Api.toScriptData (42 :: Integer))

  rendered = renderTx tx

  expectedReferenceScript =
    case referenceScript of
      Api.ReferenceScript (Api.ScriptInAnyLang language script) ->
        "ReferenceScript " <> show language <> " " <> show (Api.hashScript script)
      Api.ReferenceScriptNone ->
        error "test reference script is missing"

  tx =
    transactionWithOutputs
      [ outputWithReferenceScript
      , outputWithoutReferenceScript
      ]

  outputWithReferenceScript =
    Api.TxOut testAddress testValue Api.TxOutDatumNone referenceScript

  outputWithoutReferenceScript =
    Api.TxOut testAddress testValue Api.TxOutDatumNone Api.ReferenceScriptNone

  testAddress =
    Api.mkScriptAddress (Api.Testnet (Api.NetworkMagic 42)) plutusScript

  testValue = Api.lovelaceToValue 2_000_000

  referenceScript = Api.mkScriptRef plutusScript

  plutusScript = Api.PlutusScriptSerialised (SBS.pack [0x50, 0x41])

transactionWithOutputs :: [Api.TxOut Api.CtxUTxO] -> Api.Tx
transactionWithOutputs outputs =
  case Api.getTxBody (Api.txSpendingUTxO mempty) of
    Api.ShelleyTxBody body scripts scriptData auxiliary validity ->
      let body' =
            body
              & Ledger.outputsTxBodyL .~ StrictSeq.fromList (Api.toLedgerTxOut <$> outputs)
       in Api.makeSignedTransaction [] (Api.ShelleyTxBody body' scripts scriptData auxiliary validity)
