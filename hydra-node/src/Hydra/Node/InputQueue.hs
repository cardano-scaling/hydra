-- | The general input queue from which the Hydra head is fed with inputs.
module Hydra.Node.InputQueue where

import Hydra.Prelude

import Control.Concurrent.Class.MonadSTM (
  check,
  isEmptyTBQueue,
  isFullTBQueue,
  lengthTBQueue,
  modifyTVar',
  orElse,
  readTBQueue,
  swapTVar,
  writeTBQueue,
  writeTVar,
 )
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq

-- | The single, required queue in the system from which a hydra head is "fed".
-- NOTE(SN): handle pattern, but likely not required as there is no need for an
-- alternative implementation
data InputQueue m key e = InputQueue
  { enqueue :: e -> m ()
  , tryEnqueue :: e -> m Bool
  -- ^ Admit an advisory input only if there is room, without blocking its producer.
  , enqueueDetached :: e -> m ()
  -- ^ Write immediately when there is room. Only a full queue needs a separate writer.
  , queueStats :: m (Natural, Int)
  -- ^ Queued items and parked items, including those awaiting readmission.
  , reenqueue :: DiffTime -> Queued e -> m ()
  , waitForInput :: key -> Queued e -> e -> m Bool
  -- ^ Hold a transaction until its input appears. The last argument is its final attempt.
  , inputsAvailable :: Set key -> m ()
  , recheckInputs :: (e -> Bool) -> (e -> Maybe key) -> m ()
  -- ^ Discard transactions in a snapshot and reindex the rest after a bulk update.
  , park :: Queued e -> m ()
  -- ^ Hold an item aside without re-enqueuing it, until 'releaseParked' moves
  -- it back onto the queue. Used for inputs that can't be processed until the
  -- node is in sync. Parked items do not count towards 'isEmpty'.
  , releaseParked :: m ()
  -- ^ Move all parked items back onto the queue, preserving their order.
  , dequeue :: m (Queued e)
  , isEmpty :: m Bool
  }

data Queued a = Queued {queuedId :: Word64, queuedItem :: a, queuedAt :: Time, retryUntil :: Maybe Time}

createInputQueue ::
  forall key m e.
  ( Ord key
  , MonadDelay m
  , MonadAsync m
  , MonadLabelledSTM m
  ) =>
  m (InputQueue m key e)
createInputQueue = do
  numThreads <- newLabelledTVarIO "num-threads" (0 :: Integer)
  nextId <- newLabelledTVarIO "nex-id" 0
  waiting <- newLabelledTVarIO "waiting-for-input" Map.empty
  ready <- newLabelledTVarIO "ready-to-retry" Seq.empty
  pending <- newLabelledTVarIO "pending-retries" (0 :: Int)
  timerRunning <- newLabelledTVarIO "retry-timer" False
  parked <- newLabelledTVarIO "parked-queue" []
  releasing <- newLabelledTVarIO "releasing-parked-count" 0
  -- XXX: We bound the _input_ queue by the _logging_ queue size! This is a
  -- hack; but we do it because it seems that the logging queue blocking
  -- prevents further processing, _unless_ the input queue is also bounded.
  -- In truth it probably makes sense for this queue to be bounded anyway.
  -- See: <https://github.com/cardano-scaling/hydra/issues/2442>
  q <- newLabelledTBQueueIO "input-queue" 100
  let write queuedAt queuedItem = do
        queuedId <- readTVar nextId
        writeTBQueue q Queued{queuedId, queuedItem, queuedAt, retryUntil = Nothing}
        modifyTVar' nextId succ
      tryWrite now item = do
        full <- isFullTBQueue q
        if full then pure False else True <$ write now item
      -- A separate ready queue lets the single consumer release transactions
      -- even when the main queue is full. Both queues of retries share a bound.
      readNext = do
        readTVar ready >>= \case
          Seq.Empty -> readTBQueue q
          item Seq.:<| rest -> do
            let readEarlier = do
                  earlier <- readTBQueue q
                  check $ queuedAt earlier <= queuedAt item
                  pure earlier
            readEarlier `orElse` do
              writeTVar ready rest
              modifyTVar' pending pred
              pure item
      release :: Time -> (Queued e, e) -> Queued e
      release now (item, lastTry)
        | retryUntil item <= Just now = item{queuedAt = now, queuedItem = lastTry}
        | otherwise = item{queuedAt = now}
      -- Allow up to 15 extra seconds while the number of missing inputs
      -- changes. Compare with the count after expiry so the timer's own
      -- removals don't prolong the wait for other payments.
      expire previous = do
        threadDelay 1
        now <- getMonotonicTime
        count <- atomically $ do
          blocked <- readTVar waiting
          let cutoff = if Map.size blocked == previous then now else addTime (-15) now
              due (item, _) = retryUntil item <= Just cutoff
              parts = Map.map (Seq.partition due) blocked
              remaining = Map.filter (not . Seq.null) $ Map.map snd parts
              -- Input references sort by hash. Keep parents ahead of children
              -- when they arrived in order and expire on the same tick.
              expired = Seq.sortOn (queuedId . fst) (foldMap fst parts)
          modifyTVar' ready (<> fmap (release now) expired)
          writeTVar waiting remaining
          writeTVar timerRunning (not $ Map.null remaining)
          pure (Map.size remaining)
        when (count > 0) $ expire count
  pure
    InputQueue
      { enqueue = \item -> do
          now <- getMonotonicTime
          atomically $ write now item
      , tryEnqueue = \item -> do
          now <- getMonotonicTime
          atomically $ tryWrite now item
      , enqueueDetached = \item -> do
          now <- getMonotonicTime
          admitted <- atomically $ do
            written <- tryWrite now item
            unless written $ modifyTVar' numThreads succ
            pure written
          unless admitted $
            void . asyncLabelled "input-queue-enqueue-detached" $
              atomically $ do
                modifyTVar' numThreads pred
                write now item
      , queueStats = atomically $ do
          queued <- lengthTBQueue q
          held <- readTVar parked
          returning <- readTVar releasing
          retries <- readTVar pending
          pure (queued, length held + returning + retries)
      , waitForInput = \key item lastTry -> do
          now <- getMonotonicTime
          let deadline = fromMaybe (addTime 5 now) (retryUntil item)
              entry = (item{retryUntil = Just deadline}, lastTry)
          (accepted, start) <- atomically $ do
            count <- readTVar pending
            if count >= 4096
              then pure (False, False)
              else do
                modifyTVar' pending succ
                if deadline <= now
                  then do
                    modifyTVar' ready (Seq.|> release now entry)
                    pure (True, False)
                  else do
                    modifyTVar' waiting $ Map.insertWith (flip (<>)) key (Seq.singleton entry)
                    running <- swapTVar timerRunning True
                    pure (True, not running)
          when start $ void $ asyncLabelled "expire-missing-inputs" $ expire 0
          pure accepted
      , inputsAvailable = \outputs -> do
          now <- getMonotonicTime
          atomically $ do
            blocked <- readTVar waiting
            unless (Map.null blocked) $ do
              let matches = Map.restrictKeys blocked outputs
              unless (Map.null matches) $ do
                writeTVar waiting $! Map.withoutKeys blocked (Map.keysSet matches)
                modifyTVar' ready (<> fmap (release now) (fold matches))
      , recheckInputs = \included missing -> do
          now <- getMonotonicTime
          atomically $ do
            count <- readTVar pending
            when (count > 0) $ do
              blocked <- readTVar waiting
              retries <- readTVar ready
              let keep = not . included . queuedItem
                  recheck (held, available) entry@(item, _) =
                    case missing (queuedItem item) of
                      Just key -> (Map.insertWith (flip (<>)) key (Seq.singleton entry) held, available)
                      Nothing -> (held, available Seq.|> release now entry)
                  (remaining, released) = foldl' recheck (Map.empty, Seq.filter keep retries) $ Seq.filter (keep . fst) (fold blocked)
              writeTVar waiting $! remaining
              writeTVar ready $! released
              writeTVar pending $! sum (Seq.length <$> remaining) + Seq.length released
      , reenqueue = \delay e -> do
          atomically $ modifyTVar' numThreads succ
          void . asyncLabelled "input-queue-reenqueue" $ do
            threadDelay delay
            now <- getMonotonicTime
            atomically $ do
              modifyTVar' numThreads pred
              writeTBQueue q e{queuedAt = now}
      , park = \e -> atomically $ modifyTVar' parked (<> [e])
      , releaseParked = do
          ps <- atomically $ do
            items <- swapTVar parked []
            modifyTVar' releasing (+ length items)
            pure items
          -- Write the items back from a separate thread (as 'reenqueue' does),
          -- and one at a time, so a full queue can't deadlock the single
          -- consumer that calls this. 'numThreads' keeps them visible to
          -- 'isEmpty' until they are all back on the queue.
          unless (null ps) $ do
            atomically $ modifyTVar' numThreads succ
            void . asyncLabelled "input-queue-release-parked" $ do
              forM_ ps $ \item -> do
                now <- getMonotonicTime
                atomically $ do
                  writeTBQueue q item{queuedAt = now}
                  modifyTVar' releasing pred
              atomically $ modifyTVar' numThreads pred
      , dequeue =
          atomically readNext
      , isEmpty = do
          atomically $ do
            n <- readTVar numThreads
            isEmpty' <- isEmptyTBQueue q
            retries <- readTVar pending
            pure (isEmpty' && n == 0 && retries == 0)
      }
