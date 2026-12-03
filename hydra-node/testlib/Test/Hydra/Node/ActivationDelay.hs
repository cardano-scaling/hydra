{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Hydra.Node.ActivationDelay where

import Hydra.Node.ActivationDelay (ActivationDelay, seconds)
import Hydra.Prelude
import Test.Hydra.Prelude
import Test.QuickCheck (choose)

instance Arbitrary ActivationDelay where
  arbitrary = seconds . fromInteger <$> choose (0, 86400)
