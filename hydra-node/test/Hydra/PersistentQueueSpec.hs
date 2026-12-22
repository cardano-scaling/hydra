-- | Tests of the 'PersistentQueue'.
module Hydra.PersistentQueueSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Control.Concurrent.Class.MonadSTM (check, newTVarIO, readTVarIO)
import Control.Concurrent.PersistentQueue (PersistentQueue, PersistentQueueLog (..), newPersistentQueue, nextPendingBatch, peekPersistentQueue, pendingBatchItems, persistentQueueStats, popBatchPersistentQueue, tryPeekPersistentQueue, writePersistentQueue)
import Control.Monad.Class.MonadAsync (concurrently, wait, withAsync)
import Control.Tracer.JSON (Envelope (message), Tracer, nullTracer, traceInTVar)
import System.Directory (createDirectory, listDirectory, removeFile)
import System.FilePath ((</>))
import Test.QuickCheck (counterexample, generate, ioProperty)
import Test.QuickCheck.Instances.Natural ()

spec :: Spec
spec = do
  it "reports the pinned batch in depth and preserves age across reload" $
    withTempDir "persistent-queue-stats" $ \dir -> do
      queue <- newPersistentQueue nullTracer dir 10
      writePersistentQueue nullTracer queue (1 :: Int)
      writePersistentQueue nullTracer queue 2
      Just delivery <- nextPendingBatch queue 10 10000
      (depth, age) <- persistentQueueStats nullTracer queue
      depth `shouldBe` 2
      reloaded <- newPersistentQueue @_ @Int nullTracer dir 10
      (restoredDepth, restoredAge) <- persistentQueueStats nullTracer reloaded
      restoredDepth `shouldBe` 2
      restoredAge `shouldSatisfy` (>= age)
      popBatchPersistentQueue nullTracer delivery
      persistentQueueStats nullTracer queue `shouldReturn` (0, 0)

  it "can be constructed" $ do
    capacity <- generate arbitrary
    withTempDir "persistent-queue" $ \dir -> do
      void $ newPersistentQueue @_ @Int nullTracer dir capacity

  prop "is persistent with capacity" $ \(items :: [Int]) -> do
    let capacity = fromIntegral $ length items
    counterexample ("capacity: " <> show capacity) $
      ioProperty $
        withTempDir "persistent-queue" $ \dir -> do
          traces <- newTVarIO []
          let tracer = traceInTVar traces "PersistentQueueSpec"
          q <- newPersistentQueue nullTracer dir capacity
          shouldNotBlock_ $ mapM (writePersistentQueue nullTracer q) items
          withAsync (writePersistentQueue tracer q 123) $ \writer -> do
            -- The full-queue trace follows the disk write. Wait for it before
            -- cancelling, so even an initially empty queue has an item to reload.
            shouldNotBlock_ . atomically $ do
              entries <- readTVar traces
              check $ PersistentQueueFull `elem` (message <$> entries)
            timeout 0.01 (wait writer) `shouldReturn` Nothing
          -- A new queue should be initialized with all the elements
          q2 <- shouldNotBlock $ newPersistentQueue @_ @Int nullTracer dir capacity
          let expected = maybe 123 head (nonEmpty items)
          shouldNotBlock (peekPersistentQueue q2) `shouldReturn` expected

  it "pop unblocks a blocked writer when at capacity" $ do
    withTempDir "persistent-queue" $ \dir -> do
      traces <- newTVarIO []
      let tracer = traceInTVar traces "PersistentQueueSpec"
      q <- newPersistentQueue tracer dir 1
      writePersistentQueue tracer q (1 :: Int)
      withAsync (writePersistentQueue tracer q 2) $ \writer -> do
        -- The writer traces 'PersistentQueueFull' right before blocking on
        -- the full queue, so this doubles as the signal it reached that point.
        shouldNotBlock_ . atomically $ do
          entries <- readTVar traces
          check $ PersistentQueueFull `elem` (message <$> entries)
        popOne tracer q
        shouldNotBlock_ $ wait writer
      peekPersistentQueue q `shouldReturn` 2

  it "does not deadlock when writing beyond capacity with a concurrent consumer" $ do
    withTempDir "persistent-queue" $ \dir -> do
      q <- newPersistentQueue nullTracer dir 10
      let items = [1 .. 100 :: Int]
      (_, received) <-
        shouldNotBlock $
          concurrently
            (forM_ items $ writePersistentQueue nullTracer q)
            ( forM items $ \_ -> do
                item <- peekPersistentQueue q
                popOne nullTracer q
                pure item
            )
      received `shouldBe` items
      listDirectory dir `shouldReturn` []

  it "pop removes the head item from memory and disk" $ do
    withTempDir "persistent-queue" $ \dir -> do
      q <- newPersistentQueue nullTracer dir 10
      forM_ [1, 2, 3 :: Int] $ writePersistentQueue nullTracer q
      peekPersistentQueue q `shouldReturn` 1
      popOne nullTracer q
      peekPersistentQueue q `shouldReturn` 2
      -- A popped item must not be reloaded on restart (it was already
      -- broadcast and would be duplicated)
      q2 <- shouldNotBlock $ newPersistentQueue @_ @Int nullTracer dir 10
      peekPersistentQueue q2 `shouldReturn` 2

  it "pop tolerates a missing backing file" $ do
    withTempDir "persistent-queue" $ \dir -> do
      q <- newPersistentQueue nullTracer dir 10
      writePersistentQueue nullTracer q (1 :: Int)
      files <- listDirectory dir
      forM_ files $ \f -> removeFile (dir </> f)
      popOne nullTracer q

  it "pop survives and traces a failing backing file deletion" $ do
    withTempDir "persistent-queue" $ \dir -> do
      traces <- newTVarIO []
      let tracer = traceInTVar traces "PersistentQueueSpec"
      q <- newPersistentQueue tracer dir 10
      writePersistentQueue tracer q (1 :: Int)
      -- Replace the backing file with a same-named directory so removeFile
      -- fails with EISDIR instead of ENOENT (works even when running as root)
      [file] <- listDirectory dir
      removeFile (dir </> file)
      createDirectory (dir </> file)
      writePersistentQueue tracer q 2
      popOne tracer q
      entries <- readTVarIO traces
      (message <$> entries) `shouldSatisfy` any isDeleteFailed
      -- The consumer keeps making progress
      peekPersistentQueue q `shouldReturn` 2

  it "traces PersistentQueueLoadFailed on a corrupt item and stays functional" $ do
    withTempDir "persistent-queue" $ \dir -> do
      writeFileBS (dir </> "1") "not-valid-cbor"
      traces <- newTVarIO []
      let tracer = traceInTVar traces "PersistentQueueSpec"
      q <- newPersistentQueue @_ @Int tracer dir 10
      entries <- readTVarIO traces
      (message <$> entries) `shouldSatisfy` any isLoadFailed
      writePersistentQueue tracer q 42
      peekPersistentQueue q `shouldReturn` 42

  it "skips only the corrupt item on load and keeps the rest" $ do
    -- The whole load used to 'fail' on the first undecodable item, and that
    -- failure was swallowed by a 'try @IOException', so one torn file after a
    -- crash dropped every pending message with only a trace.
    withTempDir "persistent-queue" $ \dir -> do
      q <- newPersistentQueue nullTracer dir 10
      forM_ [1 .. 5 :: Int] $ writePersistentQueue nullTracer q
      writeFileBS (dir </> "3") "not-valid-cbor"

      traces <- newTVarIO []
      let tracer = traceInTVar traces "PersistentQueueSpec"
      reloaded <- newPersistentQueue @_ @Int tracer dir 10
      entries <- readTVarIO traces
      (message <$> entries) `shouldSatisfy` any isLoadFailed
      drainPersistentQueue tracer reloaded `shouldReturn` [1, 2, 4, 5]

  it "does not reuse indices of still pending items after a corrupt load" $ do
    -- The same failure path reset the next index to 1, so subsequent writes
    -- overwrote files 1, 2, 3... that were still pending.
    withTempDir "persistent-queue" $ \dir -> do
      q <- newPersistentQueue nullTracer dir 10
      forM_ [1 .. 5 :: Int] $ writePersistentQueue nullTracer q
      writeFileBS (dir </> "3") "not-valid-cbor"

      reloaded <- newPersistentQueue @_ @Int nullTracer dir 10
      writePersistentQueue nullTracer reloaded 6
      drainPersistentQueue nullTracer reloaded `shouldReturn` [1, 2, 4, 5, 6]

  it "does not let a later quarantine overwrite an earlier one" $ do
    -- 'quarantine' renames onto '<idx>.undecodable' unconditionally, and
    -- '.undecodable' names do not parse as indices, so once no live item
    -- remains 'nextIx' used to fall back to 1 - reissuing the very index a
    -- prior restart had already quarantined. A second torn file at that
    -- index then clobbered the first one's forensic copy on the next load.
    withTempDir "persistent-queue" $ \dir -> do
      writeFileBS (dir </> "1") "not-valid-cbor-A"
      _ <- newPersistentQueue @_ @Int nullTracer dir 10
      listDirectory dir `shouldReturn` ["1.undecodable"]

      reloaded <- newPersistentQueue @_ @Int nullTracer dir 10
      writePersistentQueue nullTracer reloaded (42 :: Int)
      [newFile] <- filter (/= "1.undecodable") <$> listDirectory dir
      newFile `shouldNotBe` "1"

      -- Corrupt the newly-written item too, so it is quarantined next reload.
      removeFile (dir </> newFile)
      writeFileBS (dir </> newFile) "not-valid-cbor-B"
      _ <- newPersistentQueue @_ @Int nullTracer dir 10

      readFileBS (dir </> "1.undecodable") `shouldReturn` "not-valid-cbor-A"

  it "peekBatch returns the FIFO prefix and popBatch removes exactly it" $ do
    withTempDir "persistent-queue" $ \dir -> do
      q <- newPersistentQueue nullTracer dir 10
      forM_ [1 .. 5 :: Int] $ writePersistentQueue nullTracer q
      Just delivery <- nextPendingBatch q 3 maxBound
      let batch = pendingBatchItems delivery
      (fst <$> batch) `shouldBe` [1, 2, 3]
      -- Peeking does not consume
      peekPersistentQueue q `shouldReturn` 1
      popBatchPersistentQueue nullTracer delivery
      peekPersistentQueue q `shouldReturn` 4
      -- Popped items must not be reloaded on restart
      q2 <- shouldNotBlock $ newPersistentQueue @_ @Int nullTracer dir 10
      peekPersistentQueue q2 `shouldReturn` 4

  it "popBatch unblocks a blocked writer when at capacity" $ do
    withTempDir "persistent-queue" $ \dir -> do
      traces <- newTVarIO []
      let tracer = traceInTVar traces "PersistentQueueSpec"
      q <- newPersistentQueue tracer dir 2
      forM_ [1, 2 :: Int] $ writePersistentQueue tracer q
      withAsync (writePersistentQueue tracer q 3) $ \writer -> do
        shouldNotBlock_ . atomically $ do
          entries <- readTVar traces
          check $ PersistentQueueFull `elem` (message <$> entries)
        Just delivery <- nextPendingBatch q 2 maxBound
        popBatchPersistentQueue tracer delivery
        shouldNotBlock_ $ wait writer
      peekPersistentQueue q `shouldReturn` 3

  it "popBatch tolerates missing backing files and traces failing deletions" $ do
    withTempDir "persistent-queue" $ \dir -> do
      traces <- newTVarIO []
      let tracer = traceInTVar traces "PersistentQueueSpec"
      q <- newPersistentQueue tracer dir 10
      forM_ [1, 2 :: Int] $ writePersistentQueue tracer q
      files <- sort <$> listDirectory dir
      case files of
        [f1, f2] -> do
          -- One file vanished (ENOENT, tolerated silently), the other
          -- becomes a directory so deletion fails with EISDIR (traced)
          removeFile (dir </> f1)
          removeFile (dir </> f2)
          createDirectory (dir </> f2)
        _ -> failure $ "expected two backing files, got: " <> show files
      Just delivery <- nextPendingBatch q 2 maxBound
      popBatchPersistentQueue tracer delivery
      entries <- readTVarIO traces
      (message <$> entries) `shouldSatisfy` any isDeleteFailed
      -- The queue keeps operating
      writePersistentQueue tracer q (3 :: Int)
      peekPersistentQueue q `shouldReturn` 3

  it "ignores a repeated acknowledgement after the next batch is acquired" $ do
    withTempDir "persistent-queue" $ \dir -> do
      q <- newPersistentQueue nullTracer dir 10
      forM_ [1, 2 :: Int] $ writePersistentQueue nullTracer q
      Just firstBatch <- nextPendingBatch q 1 maxBound
      popBatchPersistentQueue nullTracer firstBatch
      Just secondBatch <- nextPendingBatch q 1 maxBound
      popBatchPersistentQueue nullTracer firstBatch
      (fst <$> pendingBatchItems secondBatch) `shouldBe` [2]
      peekPersistentQueue q `shouldReturn` 2
      popBatchPersistentQueue nullTracer secondBatch
      tryPeekPersistentQueue q `shouldReturn` Nothing

  it "keeps the in-flight batch pinned across retries" $ do
    withTempDir "persistent-queue" $ \dir -> do
      q <- newPersistentQueue nullTracer dir 10
      forM_ [1, 2 :: Int] $ writePersistentQueue nullTracer q
      Just batch <- nextPendingBatch q 50 maxBound
      (fst <$> pendingBatchItems batch) `shouldBe` [1, 2]
      -- Messages arriving while a send is in flight (e.g. during a transient
      -- gRPC retry) must not grow the retried batch: the compare-fail dedup
      -- in putMessage would declare a grown batch delivered and its
      -- never-sent tail would be popped and lost.
      writePersistentQueue nullTracer q 3
      Just retried <- nextPendingBatch q 50 maxBound
      (fst <$> pendingBatchItems retried) `shouldBe` [1, 2]
      -- After a successful send the pin is cleared and the next batch picks
      -- up the remaining messages.
      popBatchPersistentQueue nullTracer retried
      Just next <- nextPendingBatch q 50 maxBound
      (fst <$> pendingBatchItems next) `shouldBe` [3]

isDeleteFailed :: PersistentQueueLog -> Bool
isDeleteFailed = \case
  PersistentQueueDeleteFailed{} -> True
  _ -> False

isLoadFailed :: PersistentQueueLog -> Bool
isLoadFailed = \case
  PersistentQueueLoadFailed{} -> True
  _ -> False

shouldNotBlock :: HasCallStack => IO a -> IO a
shouldNotBlock action = do
  -- Generous enough to survive heavy parallel load on CI; the goal is to
  -- detect a hung action, not benchmark responsiveness.
  timeout 5 action >>= \case
    Nothing -> failure "blocked unexpectedly"
    Just a -> pure a

shouldNotBlock_ :: HasCallStack => IO a -> IO ()
shouldNotBlock_ = shouldNotBlock . void

-- | Pop everything currently queued, in order.
drainPersistentQueue :: Tracer IO PersistentQueueLog -> PersistentQueue IO a -> IO [a]
drainPersistentQueue tracer q =
  tryPeekPersistentQueue q >>= \case
    Nothing -> pure []
    Just item -> do
      popOne tracer q
      (item :) <$> drainPersistentQueue tracer q

popOne :: Tracer IO PersistentQueueLog -> PersistentQueue IO a -> IO ()
popOne tracer queue = do
  Just batch <- nextPendingBatch queue 1 maxBound
  popBatchPersistentQueue tracer batch
