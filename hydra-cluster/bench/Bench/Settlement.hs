module Bench.Settlement where

import Hydra.Prelude

import Control.Concurrent.Class.MonadSTM (check, modifyTVar', writeTVar)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

data Event = Event
  { submittedAt :: UTCTime
  , validAt :: Maybe UTCTime
  , invalidAt :: Maybe UTCTime
  , confirmedAt :: Maybe UTCTime
  , refusals :: Int
  }
  deriving stock (Generic, Eq, Show)

-- | Each client tracks its own transaction IDs, even when every client
-- observes the same snapshot.
data Settlement m txid = Settlement
  { submitting :: TVar m Bool
  , pendingIds :: TVar m (Set txid)
  , processedTxs :: TVar m (Map.Map txid Event)
  }

newSettlement :: (MonadLabelledSTM m, Ord txid) => [txid] -> m (Settlement m txid)
newSettlement ids = do
  submitting <- newLabelledTVarIO "submitting" True
  pendingIds <- newLabelledTVarIO "pendingIds" $ Set.fromList ids
  processedTxs <- newLabelledTVarIO "registry-processed-txs" mempty
  pure Settlement{submitting, pendingIds, processedTxs}

finishSubmitting :: MonadSTM m => Settlement m txid -> STM m ()
finishSubmitting Settlement{submitting} = writeTVar submitting False

-- | A local rejection can be followed by a confirmed snapshot.
recordInvalid :: (MonadSTM m, Ord txid) => Settlement m txid -> txid -> UTCTime -> STM m ()
recordInvalid Settlement{processedTxs} identifier now =
  modifyTVar' processedTxs $ Map.adjust (\e -> e{invalidAt = Just now}) identifier

recordConfirmations :: (MonadSTM m, Ord txid) => Settlement m txid -> [txid] -> UTCTime -> STM m ()
recordConfirmations Settlement{pendingIds, processedTxs} ids now = do
  remaining <- readTVar pendingIds
  submitted <- readTVar processedTxs
  let confirmed = Set.filter (`Map.member` submitted) $ Set.intersection (Set.fromList ids) remaining
  unless (Set.null confirmed) $ do
    writeTVar pendingIds $! Set.difference remaining confirmed
    modifyTVar' processedTxs $ \events ->
      Set.foldl' (flip $ Map.adjust (\e -> e{confirmedAt = Just now})) events confirmed

-- | Only progress on the dataset restarts the idle timer. In closed-loop
-- mode submission itself waits for confirmations, so start watching at once.
waitForStall :: MonadTimer m => DiffTime -> Bool -> [Settlement m txid] -> m Int
waitForStall idle closedLoop clients = do
  unless closedLoop $ atomically $ forM_ clients $ \client ->
    readTVar (submitting client) >>= check . not
  atomically outstanding >>= go
 where
  outstanding = sum <$> traverse (fmap Set.size . readTVar . pendingIds) clients
  go 0 = pure 0
  go n = do
    result <- timeout idle $ atomically $ do
      remaining <- outstanding
      check (remaining < n)
      pure remaining
    maybe (pure n) go result

-- | Keep the confirmation count independent of local validation events.
-- A rejection or a failed fanout still fails the scenario.
scenarioFailure :: Int -> Int -> Int -> Either e Int -> Bool -> Maybe Text
scenarioFailure expected confirmed invalid fanout incrementalComplete =
  case reasons of
    [] -> Nothing
    _ -> Just $ T.intercalate ", " reasons
 where
  reasons =
    ["confirmed " <> show confirmed <> " of " <> show expected <> " txs" | confirmed /= expected]
      <> [show invalid <> " locally invalid txs" | invalid > 0]
      <> ["fanout did not finalize" | isLeft fanout]
      <> ["incomplete incremental operations" | not incrementalComplete]

analyze :: Event -> Maybe (UTCTime, Maybe NominalDiffTime, NominalDiffTime)
analyze Event{submittedAt, validAt, confirmedAt} = do
  conf <- confirmedAt
  pure (submittedAt, (`diffUTCTime` submittedAt) <$> validAt, conf `diffUTCTime` submittedAt)
