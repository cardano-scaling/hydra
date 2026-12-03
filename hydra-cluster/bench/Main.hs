{-# LANGUAGE DuplicateRecordFields #-}

module Main where

import Bench.Counts qualified as Count
import Hydra.Prelude
import Test.Hydra.Prelude

import Bench.EndToEnd (BenchRunOptions (..), bench, benchDemo)
import Bench.Lifecycle (runLifecycle)
import Bench.Options (Options (..), UTxOSize (..), benchOptionsParser)
import Bench.Summary (Summary (..), SystemStats, errorSummary, markdownReport, matrixMarkdownReport, textReport)
import Data.Aeson (eitherDecodeFileStrict', encodeFile, object, (.=))
import Data.Secret (Secret)
import Data.Text qualified as T
import Hydra.Cardano.Api (PaymentKey, SigningKey)
import Hydra.Cluster.Fixture (Actor (..))
import Hydra.Cluster.Util (keysFor)
import Hydra.Generator (Dataset (..), generateConstantUTxODataset, generateDemoUTxODataset, generateGrowingUTxODataset, generateLargeUTxODataset, generateMixedUTxODataset)
import Options.Applicative (execParser)
import System.Directory (createDirectoryIfMissing, listDirectory, removeDirectoryRecursive)
import System.Environment (withArgs)
import System.FilePath (takeDirectory, (</>))
import Test.HUnit.Lang (formatFailureReason)
import Test.QuickCheck (generate)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  execParser benchOptionsParser >>= \case
    StandaloneOptions{outputDirectory, timeoutSeconds, startingNodeId, datasetFiles, incrementalOps, waitForTxValid, cborClients} -> do
      datasets <- forM datasetFiles loadDataset
      putTextLn $ "Running benchmark with datasets: " <> show datasetFiles
      let action = bench startingNodeId timeoutSeconds BenchRunOptions{incrementalOps, waitForTxValid, cborClients}
      results <- forM datasets $ \dataset ->
        withTempDir "bench-dataset" $ \dir -> do
          threadDelay 10
          runSingle dataset dir action
      summarizeResults outputDirectory results
    DemoOptions{outputDirectory, numberOfTxs = requestedTxs, timeoutSeconds, networkId, nodeSocket, hydraClients, pumbaCommand, cborClients} -> do
      let numberOfTxs = Count.transactionCount requestedTxs
      (_, faucetSk) <- keysFor Faucet
      dataset <- generateDemoUTxODataset networkId nodeSocket faucetSk (length hydraClients) numberOfTxs
      workDir <- maybe (createTempDir "bench-demo") checkEmpty outputDirectory
      results <-
        runSingle dataset workDir $
          benchDemo networkId nodeSocket timeoutSeconds hydraClients pumbaCommand BenchRunOptions{incrementalOps = False, waitForTxValid = False, cborClients}
      summarizeResults outputDirectory [results]
      removeDirectoryRecursive workDir
    DatasetOptions{outputDirectory, timeoutSeconds, datasetUTxO, numberOfTxs = requestedTxs, clusterSize, startingNodeId, incrementalOps, waitForTxValid, cborClients, generationSeed} -> do
      let numberOfTxs = Count.transactionCount requestedTxs
      (_, faucetSk) <- keysFor Faucet
      workDir <- maybe (createTempDir "bench-e2e") checkEmpty outputDirectory
      let action = bench startingNodeId timeoutSeconds BenchRunOptions{incrementalOps, waitForTxValid, cborClients}
      dataset <- runGen generationSeed $ datasetGen faucetSk datasetUTxO clusterSize numberOfTxs
      saveDataset (workDir </> "dataset.json") dataset
      putStrLn $ "Saved dataset in: " <> (workDir </> "dataset.json")
      results <- do
        -- XXX: Wait between each bench run to give the OS time to cleanup resources??
        threadDelay 10
        runSingle dataset workDir action
      summarizeResults outputDirectory [results]
    LifecycleOptions{outputDirectory, lifecycleTxs, timeoutSeconds, startingNodeId, generationSeed, lifecycleSettings} -> do
      let numberOfTxs = Count.lifecycleCount lifecycleTxs
      (_, faucetSk) <- keysFor Faucet
      workDir <- maybe (createTempDir "head-lifecycle") checkEmpty outputDirectory
      dataset <- runGen (generationSeed <|> Just 42) $ generateConstantUTxODataset faucetSk 3 numberOfTxs
      saveDataset (workDir </> "dataset.json") dataset
      runLifecycle startingNodeId timeoutSeconds lifecycleSettings workDir dataset
    MatrixOptions{outputDirectory, timeoutSeconds, numberOfTxs = requestedTxs, startingNodeId, clusterSizes, utxoShapes, incrementalModes, waitForTxValidModes, cborClients, generationSeed} -> do
      let numberOfTxs = Count.transactionCount requestedTxs
      (_, faucetSk) <- keysFor Faucet
      -- NOTE: Unlike a standalone matrix run, the docs pipeline points
      -- --output-directory at the shared benchmarks/ directory that already
      -- holds other reports (tx-cost, ledger-bench, end-to-end-benchmarks.md),
      -- so we must not require it to be empty. Per-cell data goes into fresh
      -- cell-N/ subdirs and the report is the distinct scenarios.md file.
      workDir <- maybe (createTempDir "bench-matrix") ensureDirectory outputDirectory
      let cells =
            [ (cs, sh, im, wt)
            | cs <- toList clusterSizes
            , sh <- utxoShapes
            , im <- incrementalModes
            , wt <- waitForTxValidModes
            ]
      putStrLn $ "Running matrix with " <> show (length cells) <> " cells"
      results <- forM (zip [0 :: Int ..] cells) $ \(i, (cs, sh, im, wt)) -> do
        let cellDir = workDir </> ("cell-" <> show i)
        createDirectoryIfMissing True cellDir
        dataset <- runGen ((+ i) <$> generationSeed) $ datasetGen faucetSk sh cs numberOfTxs
        let labelled = dataset{title = Just (matrixCellTitle cs sh im wt)}
        saveDataset (cellDir </> "dataset.json") labelled
        threadDelay 10
        let nodeIdOffset = startingNodeId + i * Count.clusterSize (foldl' max (head clusterSizes) (tail clusterSizes))
        let action = bench nodeIdOffset timeoutSeconds BenchRunOptions{incrementalOps = im, waitForTxValid = wt, cborClients}
        -- Run the cluster in a throwaway dir, not 'cellDir': node working state
        -- (etcd WAL, cardano-node db, logs) must not reach the published docs.
        -- Only 'dataset.json' and the aggregated 'scenarios.md' are kept.
        withTempDir ("bench-matrix-cell-" <> show i) $ \runDir ->
          runSingle labelled runDir action
      summarizeMatrixResults outputDirectory results
    GenerateOptions{datasetUTxO, numberOfTxs = requestedTxs, clusterSize, datasetTitle, generationSeed, outputFile} -> do
      let numberOfTxs = Count.transactionCount requestedTxs
      (_, faucetSk) <- keysFor Faucet
      dataset <- runGen generationSeed $ datasetGen faucetSk datasetUTxO clusterSize numberOfTxs
      saveDataset outputFile $ maybe dataset (\t -> dataset{title = Just t}) datasetTitle
 where
  -- Same generation size as QuickCheck's 'generate' so seeded and unseeded
  -- datasets have the same shape.
  runGen :: Maybe Int -> Gen a -> IO a
  runGen = \case
    Nothing -> generate
    Just seed -> \gen -> pure $ unGen gen (mkQCGen seed) 30

  datasetGen :: Secret (SigningKey PaymentKey) -> UTxOSize -> Count.ClusterSize -> Int -> Gen Dataset
  datasetGen faucetSk shape clusterSize numberOfTxs =
    case shape of
      Constant -> generateConstantUTxODataset faucetSk (Count.clusterSize clusterSize) numberOfTxs
      Growing -> generateGrowingUTxODataset faucetSk (Count.clusterSize clusterSize) numberOfTxs
      Mixed -> generateMixedUTxODataset faucetSk (Count.clusterSize clusterSize) numberOfTxs
      Plateau plateauSize -> generateLargeUTxODataset faucetSk (Count.clusterSize clusterSize) numberOfTxs (Count.positiveCount plateauSize)

  matrixCellTitle :: Count.ClusterSize -> UTxOSize -> Bool -> Bool -> Text
  matrixCellTitle cs sh im wt =
    "Nodes="
      <> T.pack (show cs)
      <> ", "
      <> T.pack (show sh)
      <> (if im then ", incremental ops on" else "")
      <> (if wt then ", wait for tx valid" else ", fire and forget")
  checkEmpty fp = do
    createDirectoryIfMissing True fp
    listDirectory fp >>= \case
      [] -> pure fp
      _files -> die $ "ERROR: Output directory not empty: " <> fp

  ensureDirectory fp = do
    createDirectoryIfMissing True fp
    pure fp

  runSingle ::
    Dataset ->
    FilePath ->
    (FilePath -> Dataset -> IO (Summary, SystemStats)) ->
    IO (Either (Dataset, FilePath, Summary, BenchmarkFailed) (Summary, SystemStats))
  runSingle dataset dir action = do
    withArgs [] $ do
      try @_ @HUnitFailure (action dir dataset) >>= \case
        Left exc -> pure $ Left (dataset, dir, errorSummary dataset exc, TestFailed exc)
        Right (summary@Summary{totalTxs, numberOfTxs, numberOfInvalidTxs}, systemStats)
          | numberOfTxs /= totalTxs -> pure $ Left (dataset, dir, summary, NotEnoughTransactions numberOfTxs totalTxs)
          | numberOfInvalidTxs == 0 -> pure $ Right (summary, systemStats)
          | otherwise -> pure $ Left (dataset, dir, summary, InvalidTransactions numberOfInvalidTxs)

  summarizeResults :: Maybe FilePath -> [Either (Dataset, FilePath, Summary, BenchmarkFailed) (Summary, SystemStats)] -> IO ()
  summarizeResults outputDirectory results = do
    -- One report covering every dataset in order: a failing dataset must not
    -- clobber or hide sibling results.
    let summaries =
          flip map results $ \case
            Left (_, _, summary, exc) -> (summary{runOutcome = Just (failureLabel exc <> refusalNote summary)}, [])
            Right s -> s
    writeBenchmarkReport outputDirectory summaries
    let failures = lefts results
    forM_ failures $ \(_, dir, _, exc) -> benchmarkFailedWith dir exc
    unless (null failures) exitFailure

  summarizeMatrixResults :: Maybe FilePath -> [Either (Dataset, FilePath, Summary, BenchmarkFailed) (Summary, SystemStats)] -> IO ()
  summarizeMatrixResults outputDirectory results = do
    -- For the matrix runner, include failed cells in the report with their
    -- error summaries so the reader can see which scenarios did not complete.
    -- A single flaky cell is logged but doesn't fail the matrix step; the
    -- generated scenarios.md keeps the remaining cells' useful data.
    let cells =
          flip map results $ \case
            Left (_, _, summary, _) -> (summary, [])
            Right s -> s
    writeMatrixReport outputDirectory cells
    forM_ (lefts results) $ \(_, dir, _, exc) -> benchmarkFailedWith dir exc
    let okCount = length (rights results)
        total = length results
    putStrLn $ "Matrix summary: " <> show okCount <> "/" <> show total <> " cells succeeded"
    when (okCount == 0) exitFailure

  loadDataset :: FilePath -> IO Dataset
  loadDataset f = do
    putStrLn $ "Reading datasets from: " <> f
    eitherDecodeFileStrict' f >>= either (die . show) pure

  saveDataset :: FilePath -> Dataset -> IO ()
  saveDataset f dataset = do
    createDirectoryIfMissing True (takeDirectory f)
    putStrLn $ "Writing dataset to: " <> f
    encodeFile f dataset

data BenchmarkFailed
  = TestFailed HUnitFailure
  | InvalidTransactions Int
  | NotEnoughTransactions Int Int

-- | Names refusals in the Outcome row, where they are the likely cause of
-- missing or invalid transactions.
refusalNote :: Summary -> Text
refusalNote Summary{numberOfRefusals}
  | numberOfRefusals > 0 = " (" <> show numberOfRefusals <> " refused submissions)"
  | otherwise = ""

-- | One-line reason for the report's Outcome row; details go to stdout via
-- 'benchmarkFailedWith'.
failureLabel :: BenchmarkFailed -> Text
failureLabel = \case
  TestFailed (HUnitFailure _ reason) ->
    case T.lines (T.pack (formatFailureReason reason)) of
      [] -> "test failure"
      (l : _) -> l
  NotEnoughTransactions actual expected -> "confirmed " <> show actual <> " of " <> show expected <> " txs"
  InvalidTransactions n -> show n <> " invalid txs"

benchmarkFailedWith :: FilePath -> BenchmarkFailed -> IO ()
benchmarkFailedWith benchDir = \case
  (TestFailed (HUnitFailure sourceLocation reason)) -> do
    putStrLn $ "Benchmark failed " <> formatLocation sourceLocation <> ": " <> formatFailureReason reason
    putStrLn $ "To re-run with same dataset, pass '--work-directory=" <> benchDir <> "' to the executable"
  (NotEnoughTransactions actual expected) -> do
    putStrLn $ "Benchmark resulted in " <> show actual <> " transactions; but wanted " <> show expected <> "."
  (InvalidTransactions n) -> do
    putStrLn $ "Benchmark has " <> show n <> " invalid transactions"
    putStrLn $
      "Check logs in "
        <> benchDir
        <> " or re-run with same dataset, passing '--work-directory="
        <> benchDir
        <> "' to the 'single' command"
 where
  formatLocation = maybe "" (\loc -> "at " <> prettySrcLoc loc)

writeBenchmarkReport :: Maybe FilePath -> [(Summary, SystemStats)] -> IO ()
writeBenchmarkReport outputDirectory summaries = do
  dumpToStdout
  whenJust outputDirectory writeReport
 where
  dumpToStdout = mapM_ putTextLn (concatMap textReport summaries)

  writeReport outputDir = do
    let reportPath = outputDir </> "end-to-end-benchmarks.md"
    putStrLn $ "Writing report to: " <> reportPath
    now <- getCurrentTime
    let report = markdownReport now summaries
    createDirectoryIfMissing True outputDir
    writeFileBS reportPath . encodeUtf8 $ unlines report
    -- Machine-readable twin: scripts/bench-e2e-diff.py prefers it and derives
    -- estimators from the raw series with one implementation for both sides.
    let jsonPath = outputDir </> "end-to-end-benchmarks.json"
    putStrLn $ "Writing report to: " <> jsonPath
    encodeFile jsonPath $
      object ["version" .= (1 :: Int), "generatedAt" .= now, "summaries" .= map fst summaries]

writeMatrixReport :: Maybe FilePath -> [(Summary, SystemStats)] -> IO ()
writeMatrixReport outputDirectory summaries = do
  mapM_ putTextLn (concatMap textReport summaries)
  whenJust outputDirectory writeReport
 where
  writeReport outputDir = do
    let reportPath = outputDir </> "scenarios.md"
    putStrLn $ "Writing matrix report to: " <> reportPath
    now <- getCurrentTime
    let report = matrixMarkdownReport now summaries
    createDirectoryIfMissing True outputDir
    writeFileBS reportPath . encodeUtf8 $ unlines report
