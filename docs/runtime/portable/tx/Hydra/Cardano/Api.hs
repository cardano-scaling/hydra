module Hydra.Cardano.Api where

import Hydra.Prelude

data ByronAddr
data PaymentKey
type Hash a = Text

type Address a = Text
type AddressInEra = Text
type TxId = Text
type PolicyId = Text
type PolicyAssets = Text
newtype Coin = Coin Integer
  deriving stock (Eq, Show, Generic)
  deriving newtype (ToJSON, FromJSON)
