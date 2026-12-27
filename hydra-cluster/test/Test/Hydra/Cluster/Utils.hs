module Test.Hydra.Cluster.Utils where

import Hydra.Prelude
import Test.Hydra.Prelude hiding (HydraTestnet (..))

import Hydra.Cardano.Api (ChainPoint, SlotNo, chainPointToSlotNo)
import Hydra.Cluster.Fixture (KnownNetwork (..))

-- | Networks where we run a local cardano-node and can use Mithril.
directNetworks :: [KnownNetwork]
directNetworks = [Preview, Preproduction, Mainnet]

forEachDirectNetwork :: String -> (KnownNetwork -> IO ()) -> Spec
forEachDirectNetwork msg action =
  forM_ directNetworks $ \network ->
    it (msg <> " (" <> show network <> ")") $ action network

chainPointToSlot :: ChainPoint -> SlotNo
chainPointToSlot chainPoint =
  fromMaybe 0 $ chainPointToSlotNo chainPoint
