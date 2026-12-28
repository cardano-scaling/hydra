module Test.SettlementSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Bench.Settlement
import Control.Concurrent.Class.MonadSTM (readTVarIO, writeTVar)
import Control.Monad.Class.MonadAsync (concurrently)
import Control.Monad.IOSim (runSimOrThrow)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

spec :: Spec
spec = describe "benchmark confirmations" $ do
  it "counts a late snapshot even without a local TxValid" $ do
    client <- newSettlement [1 :: Int]
    now <- getCurrentTime
    atomically $ do
      writeTVar (processedTxs client) $ Map.singleton 1 (Event now Nothing Nothing Nothing 0)
      recordInvalid client 1 now
      finishSubmitting client
    readTVarIO (pendingIds client) `shouldReturn` Set.singleton 1
    atomically $ do
      recordConfirmations client [1] (addUTCTime 2 now)
      recordConfirmations client [1] (addUTCTime 3 now)
    waitForStall 60 False [client] `shouldReturn` 0
    events <- readTVarIO (processedTxs client)
    (Map.lookup 1 events >>= analyze) `shouldBe` Just (now, Nothing, 2)
    (Map.lookup 1 events >>= invalidAt) `shouldBe` Just now

  it "reports local invalids even if every payment later confirms" $ do
    scenarioFailure 1 1 1 (Right 1) True `shouldBe` Just "1 locally invalid txs"

  it "reports failed fanout even after all payments confirm" $ do
    scenarioFailure 2 2 0 (Left ()) True `shouldBe` Just "fanout did not finalize"
    scenarioFailure 2 1 0 (Left ()) True `shouldBe` Just "confirmed 1 of 2 txs, fanout did not finalize"
    scenarioFailure 2 2 0 (Right 2) True `shouldBe` Nothing

  it "reports missing incremental operations" $ do
    scenarioFailure 2 2 0 (Right 2) False `shouldBe` Just "incomplete incremental operations"

  it "ignores a snapshot for a payment that has not been submitted" $ do
    client <- newSettlement [1 :: Int]
    now <- getCurrentTime
    atomically $ recordConfirmations client [1] now
    readTVarIO (pendingIds client) `shouldReturn` Set.singleton 1

  it "counts only outstanding dataset payments when confirmations stop" $ do
    alice <- newSettlement [1 :: Int, 2]
    bob <- newSettlement [3]
    now <- getCurrentTime
    atomically $ do
      writeTVar (processedTxs alice) $ Map.singleton 1 (Event now Nothing Nothing Nothing 0)
      finishSubmitting alice
      finishSubmitting bob
      recordConfirmations alice [1, 1, 3] now
      recordConfirmations bob [1] now
    waitForStall 0.01 False [alice, bob] `shouldReturn` 2

  it "bounds the wait while a closed-loop sender is blocked" $ do
    client <- newSettlement [1 :: Int]
    waitForStall 0.01 True [client] `shouldReturn` 1

  it "starts after all submissions and resets only on new confirmations" $ do
    let result = runSimOrThrow $ do
          alice <- newSettlement [1 :: Int, 2]
          bob <- newSettlement [3]
          now <- getCurrentTime
          atomically $ do
            writeTVar (processedTxs alice) $ Map.fromList [(i, Event now Nothing Nothing Nothing 0) | i <- [1, 2]]
            finishSubmitting alice
          let deliver = do
                threadDelay 70
                atomically $ finishSubmitting bob
                threadDelay 50
                atomically $ recordConfirmations alice [1] now
                threadDelay 50
                atomically $ do
                  recordInvalid alice 2 now
                  recordConfirmations alice [1, 3] now
          start <- getMonotonicTime
          (missing, ()) <- concurrently (waitForStall 60 False [alice, bob]) deliver
          end <- getMonotonicTime
          pure (missing, diffTime end start)
    result `shouldBe` (2, 180)
