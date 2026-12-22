module Hydra.Node.InputQueueSpec where

import Hydra.Prelude

import Control.Monad.IOSim (IOSim, SimEventType (EventThreadForked), runSimOrThrow, runSimTrace, traceEvents, traceResult)
import Hydra.Node.InputQueue (Queued (queuedId, queuedItem), createInputQueue, dequeue, enqueue, enqueueDetached, isEmpty, park, queueStats, tryEnqueue)
import Test.Hspec (Spec, it, shouldBe)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (NonEmptyList (NonEmpty), Property, counterexample)
import Test.Util (isContinuous)

spec :: Spec
spec = do
  it "samples a full queue and refuses advisory admission without blocking" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue
          forM_ [1 .. 100 :: Int] $ enqueue q
          admitted <- tryEnqueue q 101
          stats <- queueStats q
          firstItem <- dequeue q
          park q firstItem
          parked <- queueStats q
          pure (admitted, stats, parked)
    result `shouldBe` (False, (100, 0), (99, 1))

  it "enqueues in order without starting a thread when there is room" $ do
    let simulation = runSimTrace $ do
          q <- createInputQueue
          enqueueDetached q (1 :: Int)
          enqueue q 2
          replicateM 2 (queuedItem <$> dequeue q)
    items <- either (fail . show) pure $ traceResult False simulation
    items `shouldBe` [1, 2]
    [tid | (_, _, _, EventThreadForked tid) <- traceEvents simulation] `shouldBe` []

  it "enqueues detached into a full queue without blocking the caller" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue
          forM_ [1 .. 100 :: Int] $ enqueue q
          enqueueDetached q 101
          notEmpty <- not <$> isEmpty q
          items <- replicateM 101 (queuedItem <$> dequeue q)
          drained <- isEmpty q
          pure (notEmpty, items, drained)
    result `shouldBe` (True, [1 .. 101], True)

  prop "adds sequential id to all enqueued items" prop_identify_enqueued_items

newtype DummyInput = DummyInput Int
  deriving newtype (Eq, Show)

prop_identify_enqueued_items :: NonEmptyList Int -> Property
prop_identify_enqueued_items (NonEmpty inputs) =
  let test :: IOSim s [Word64]
      test = do
        q <- createInputQueue
        forM inputs $ \i -> do
          enqueue q i
          queuedId <$> dequeue q
      ids = runSimOrThrow test
   in isContinuous ids
        & counterexample ("queued ids: " <> show ids)
