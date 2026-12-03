module Test.Hydra.Cluster.MithrilSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Control.Concurrent.Class.MonadSTM (readTVarIO)
import Control.Lens ((^?))
import Control.Tracer.JSON (Envelope (..), Tracer, traceInTVar)
import Data.Aeson.Lens (key)
import Hydra.Cluster.Fixture (KnownNetwork (..))
import Hydra.Cluster.Fixture qualified as Fixture
import Hydra.Cluster.Mithril (MithrilLog (..), downloadLatestSnapshotTo, mithrilConfig)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))
import Test.Hydra.Cluster.Utils (forEachKnownNetwork)

spec :: Spec
spec = parallel $ do
  describe "Mithril configuration" $ do
    forM_ [Fixture.Preview, Fixture.Preproduction, Fixture.Mainnet] $ \network ->
      it ("supports " <> show network) $ mithrilConfig network `shouldSatisfy` isRight
    forM_ [BlockfrostPreview, BlockfrostPreprod, BlockfrostMainnet] $ \network ->
      it ("rejects " <> show network <> " before starting a download") $ mithrilConfig network `shouldSatisfy` isLeft
  -- Talks to real mithril aggregators and fetches verification keys from
  -- GitHub; external availability must not block PR CI.
  around_ onlyNightly $
    describe "downloadLatestSnapshotTo @nightly" $
      forEachKnownNetwork "invokes mithril-client correctly" $ \network -> do
        let blockfrostNetworks = [BlockfrostPreview, BlockfrostPreprod, BlockfrostMainnet]
        when (network `elem` blockfrostNetworks) $ pendingWith "Blockfrost doesn't need mithril to run"
        -- TODO: re-enable once the release-preprod aggregator is reachable again
        when (network == Fixture.Preproduction) $ pendingWith "release-preprod mithril aggregator is unreachable"
        config <- either fail pure $ mithrilConfig network
        (tracer, getTraces) <- captureTracer "MithrilSpec"
        withTempDir ("mithril-download-" <> show network) $ \tmpDir -> do
          let dbPath = tmpDir </> "db"
          doesDirectoryExist dbPath `shouldReturn` False
          raceLabelled_
            ("download-latest-snapshot-to", downloadLatestSnapshotTo tracer config tmpDir)
            ("wait-for-download", waitForDownload getTraces)

-- | Wait for the 'StdErr' message to indicate it starts downloading.
waitForDownload :: HasCallStack => IO [Envelope MithrilLog] -> IO ()
waitForDownload getTraces = do
  traces <- getTraces
  unless (any isRightTrace traces) $ do
    threadDelay 1
    waitForDownload getTraces
 where
  isRightTrace = \case
    Envelope{message = StdErr{output}} ->
      isJust $ output ^? key "files_downloaded"
    _ -> False

-- | Create a tracer that captures all messages and a function to retrieve all
-- traces captured.
captureTracer :: Text -> IO (Tracer IO a, IO [Envelope a])
captureTracer namespace = do
  traces <- newLabelledTVarIO "capture-tracer" []
  let tracer = traceInTVar traces namespace
  pure (tracer, readTVarIO traces)
