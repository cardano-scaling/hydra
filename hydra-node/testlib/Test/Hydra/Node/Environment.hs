{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Hydra.Node.Environment where

import Hydra.Prelude ((<$>))
import Test.Hydra.Prelude

import Hydra.Node.Environment (Environment, EnvironmentView, environmentView)
import Test.Hydra.Node.ActivationDelay ()
import Test.Hydra.Node.UnsyncedPeriod ()
import Test.Hydra.Tx.Gen ()
import Test.QuickCheck.Instances.Text ()

instance Arbitrary Environment where
  arbitrary = genericArbitrary
  shrink = genericShrink

instance Arbitrary EnvironmentView where
  arbitrary = environmentView <$> arbitrary
  shrink = genericShrink
