-- | Mithril client to bootstrap cardano nodes in the hydra-cluster.
module Hydra.Cluster.Mithril (MithrilLog (..), MithrilConfig, mithrilConfig, downloadLatestSnapshotTo) where

import Hydra.Prelude

import Control.Tracer (Tracer, traceWith)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Hydra.Cluster.Fixture (KnownNetwork (..))
import Network.HTTP.Simple (getResponseBody, httpBS, parseRequest)
import System.IO.Error (isEOFError)
import System.Process.Typed (createPipe, getStderr, proc, setStderr, withProcessWait_)

data MithrilLog
  = StartSnapshotDownload {network :: KnownNetwork, directory :: FilePath}
  | -- | Output captured directly from mithril-client stderr.
    StdErr {output :: Value}
  | -- | Non-JSON line captured from mithril-client stderr.
    StdErrLine {raw :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

-- | All endpoints for a supported direct-chain network, selected together.
data MithrilConfig = MithrilConfig KnownNetwork String String String
  deriving stock (Eq, Show)

mithrilConfig :: KnownNetwork -> Either String MithrilConfig
mithrilConfig network = do
  deployment <- case network of
    Mainnet -> Right "release-mainnet"
    Preproduction -> Right "release-preprod"
    Preview -> Right "pre-release-preview"
    BlockfrostPreview -> Left "Mithril requires a direct-chain network"
    BlockfrostPreprod -> Left "Mithril requires a direct-chain network"
    BlockfrostMainnet -> Left "Mithril requires a direct-chain network"
  let configRoot = "https://raw.githubusercontent.com/IntersectMBO/mithril/main/mithril-infra/configuration/" <> deployment
  pure $
    MithrilConfig
      network
      (configRoot <> "/genesis.vkey")
      (configRoot <> "/ancillary.vkey")
      ("https://aggregator." <> deployment <> ".api.mithril.network/aggregator")

-- | Downloads and unpacks the latest snapshot into db/ in the given directory.
downloadLatestSnapshotTo :: Tracer IO MithrilLog -> MithrilConfig -> FilePath -> IO ()
downloadLatestSnapshotTo tracer (MithrilConfig network genesisKeyURL ancillaryKeyURL aggregatorEndpoint) directory = do
  traceWith tracer StartSnapshotDownload{network, directory}
  genesisKey <- parseRequest genesisKeyURL >>= httpBS <&> getResponseBody
  ancillaryKey <- parseRequest ancillaryKeyURL >>= httpBS <&> getResponseBody
  let cmd =
        setStderr createPipe $
          proc mithrilExe $
            concat
              [ ["--origin-tag", "HYDRA"]
              , ["--aggregator-endpoint", aggregatorEndpoint]
              , ["cardano-db", "download", "latest"]
              , -- Use the v2 (CardanoDatabase) backend. Since the 2630.0
                -- distribution the aggregator no longer certifies the v1
                -- backend, so a plain 'cardano-db download' (v1) fails.
                ["--backend", "v2"]
              , ["--include-ancillary"]
              , ["--genesis-verification-key", decodeUtf8 genesisKey]
              , ["--ancillary-verification-key", decodeUtf8 ancillaryKey]
              , ["--download-dir", directory]
              , ["--json"]
              ]
  withProcessWait_ cmd traceStderr
 where
  -- Note: Minor hack; we use a different version of the mithril-client for
  -- these networks. Hopefully this can be removed, one day.
  mithrilExe = "mithril-client"

  traceStderr p =
    ignoreEOFErrors . forever $ do
      bytes <- BS.hGetLine (getStderr p)
      case Aeson.eitherDecodeStrict bytes of
        Left _err -> traceWith tracer StdErrLine{raw = decodeUtf8 bytes}
        Right output -> traceWith tracer StdErr{output}

  ignoreEOFErrors =
    handleJust (guard . isEOFError) (const $ pure ())
