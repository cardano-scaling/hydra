module Main where

import Hydra.Cardano.Api.PrettySpec qualified
import Test.Hydra.TastyMain (defaultMainHydra, testSpec)

main :: IO ()
main =
  defaultMainHydra
    "hydra-cardano-api"
    [ testSpec "Cardano.Api.Pretty" Hydra.Cardano.Api.PrettySpec.spec
    ]
