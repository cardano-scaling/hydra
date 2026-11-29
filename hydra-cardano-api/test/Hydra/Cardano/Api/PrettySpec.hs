module Hydra.Cardano.Api.PrettySpec where

import Hydra.Cardano.Api qualified as Api
import Hydra.Cardano.Api.Pretty (prettyDatumUtxo)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "prettyDatumUtxo" $ do
    it "renders supplemental datums" $
      prettyDatumUtxo supplementalDatum `shouldBe` "TxOutSupplementalDatum 42"
 where
  supplementalDatum =
    Api.TxOutSupplementalDatum (Api.toScriptData (42 :: Integer))
