module Hydra.Node.InputQueueSpec where

import Hydra.Prelude

import Control.Monad.IOSim (IOSim, SimEventType (EventThreadForked), runSimOrThrow, runSimTrace, traceEvents, traceResult)
import Data.Set qualified as Set
import Hydra.Node.InputQueue (InputQueue, Queued (queuedId, queuedItem), createInputQueue, dequeue, enqueue, enqueueDetached, inputsAvailable, isEmpty, park, queueStats, recheckInputs, tryEnqueue, waitForInput)
import Test.Hspec (Spec, it, shouldBe)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (NonEmptyList (NonEmpty), Property, counterexample)
import Test.Util (isContinuous)

spec :: Spec
spec = do
  it "samples a full queue and refuses advisory admission without blocking" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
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
          q <- createInputQueue @Int
          enqueueDetached q (1 :: Int)
          enqueue q 2
          replicateM 2 (queuedItem <$> dequeue q)
    items <- either (fail . show) pure $ traceResult False simulation
    items `shouldBe` [1, 2]
    [tid | (_, _, _, EventThreadForked tid) <- traceEvents simulation] `shouldBe` []

  it "enqueues detached into a full queue without blocking the caller" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          forM_ [1 .. 100 :: Int] $ enqueue q
          enqueueDetached q 101
          notEmpty <- not <$> isEmpty q
          items <- replicateM 101 (queuedItem <$> dequeue q)
          drained <- isEmpty q
          pure (notEmpty, items, drained)
    result `shouldBe` (True, [1 .. 101], True)

  it "only retries transactions waiting for the new input, in arrival order" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          forM_ [(1, 10), (2, 20), (1, 30 :: Int)] $ \(key, item) -> do
            enqueue q item
            queued <- dequeue q
            void $ waitForInput q key queued (negate item)
          inputsAvailable q (Set.singleton 1)
          released <- replicateM 2 (queuedItem <$> dequeue q)
          pending <- queueStats q
          threadDelay 7
          expired <- queuedItem <$> dequeue q
          drained <- isEmpty q
          pure (released, pending, expired, drained)
    result `shouldBe` ([10, 30], (0, 1), -20, True)

  it "retries expired payments in arrival order across different inputs" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          forM_ [3, 1, 2] $ holdPayment q
          threadDelay 6
          replicateM 3 (queuedItem <$> dequeue q)
    result `shouldBe` [-3, -1, -2]

  it "keeps the original deadline across missing inputs even with a full queue" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          enqueue q (0 :: Int)
          initial <- dequeue q
          void $ waitForInput q 1 initial (-1)
          threadDelay 3
          inputsAvailable q (Set.singleton 1)
          retried <- dequeue q
          void $ waitForInput q 2 retried (-1)
          forM_ [1 .. 100] $ enqueue q
          threadDelay 3
          replicateM 101 (queuedItem <$> dequeue q)
    result `shouldBe` ([1 .. 100] <> [-1])

  it "delays expiry while the backlog changes, then expires on the first quiet tick" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          holdPayment q 1
          threadDelay 4.5
          holdPayment q 2
          threadDelay 1
          enqueue q 3
          nextItem <- queuedItem <$> dequeue q
          expired <- queuedItem <$> dequeue q
          now <- getMonotonicTime
          pure (nextItem, expired, now)
    result `shouldBe` (3, -1, Time 6)

  it "does not extend a wait when the timer expires another payment" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          holdPayment q 1
          threadDelay 0.5
          holdPayment q 2
          replicateM 2 $ (,) . queuedItem <$> dequeue q <*> getMonotonicTime
    result `shouldBe` [(-1, Time 5), (-2, Time 6)]

  it "limits the wait to twenty seconds even if the backlog keeps growing" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          holdPayment q 1
          threadDelay 0.5
          forM_ [2 .. 20] $ \key -> threadDelay 1 >> holdPayment q key
          (,) . queuedItem <$> dequeue q <*> getMonotonicTime
    result `shouldBe` (-1, Time 20)

  it "drops confirmed payments from both queues and checks the new snapshot for inputs" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          forM_ [1 .. 4] $ \i -> do
            enqueue q i
            queued <- dequeue q
            void $ waitForInput q i queued (negate i)
          inputsAvailable q (Set.singleton 1)
          recheckInputs q (<= 2) (\i -> if i == 3 then Nothing else Just 5)
          inputsAvailable q (Set.singleton 5)
          threadDelay 7
          (,) <$> replicateM 2 (queuedItem <$> dequeue q) <*> isEmpty q
    result `shouldBe` ([3, 4], True)

  it "bounds waiting transactions even when all depend on the same input" $ do
    let result = runSimOrThrow $ do
          q <- createInputQueue @Int
          let hold = do
                enqueue q ()
                item <- dequeue q
                waitForInput q 1 item ()
          replicateM_ 4096 hold
          full <- hold
          inputsAvailable q (Set.singleton 1)
          stats <- queueStats q
          void $ dequeue q
          accepted <- hold
          pure (full, stats, accepted)
    result `shouldBe` (False, (0, 4096), True)

  prop "adds sequential id to all enqueued items" prop_identify_enqueued_items

-- Negative values identify the final attempt.
holdPayment :: InputQueue (IOSim s) Int Int -> Int -> IOSim s ()
holdPayment q key = do
  enqueue q key
  item <- dequeue q
  void $ waitForInput q key item (negate key)

newtype DummyInput = DummyInput Int
  deriving newtype (Eq, Show)

prop_identify_enqueued_items :: NonEmptyList Int -> Property
prop_identify_enqueued_items (NonEmpty inputs) =
  let test :: IOSim s [Word64]
      test = do
        q <- createInputQueue @Int
        forM inputs $ \i -> do
          enqueue q i
          queuedId <$> dequeue q
      ids = runSimOrThrow test
   in isContinuous ids
        & counterexample ("queued ids: " <> show ids)
