module Hydra.Chain.BlockfrostSpec where

import Hydra.Prelude
import Test.Hspec

import Blockfrost.Client qualified as Client
import Control.Concurrent.Class.MonadSTM (newTVarIO, takeTMVar, writeTQueue)
import Control.Exception (IOException)
import Control.Retry (RetryPolicyM, limitRetries)
import Control.Tracer (nullTracer)
import Control.Tracer.JSON (Tracer)
import Data.Text qualified as T
import Hydra.Cardano.Api (serialiseToRawBytesHexText)
import Hydra.Chain.Blockfrost (blockfrostSubmissionClient, memoizeIO, retryOnBlockfrostError)
import Hydra.Chain.Blockfrost.Client (APIBlockfrostError (..), BlockfrostException (..), TxHash (..), isRetryable, toCardanoAssetName)
import Hydra.Chain.Blockfrost.Client qualified as Blockfrost
import Hydra.Chain.Direct.Handlers (CardanoChainLog)
import System.IO (hClose, hPutStr)
import System.IO.Temp (withSystemTempFile)
import Test.Hydra.Prelude (failAfter)
import Test.Hydra.Tx.Gen ()
import Test.QuickCheck (arbitrary, generate)

retry :: RetryPolicyM IO
retry = limitRetries 3

spec :: Spec
spec = do
  describe "toCardanoAssetName" $ do
    -- Regression for #2923: getAssetDetails decodes asset_name: null as Nothing.
    it "decodes a null asset name as empty" $ do
      assetName <- toCardanoAssetName Nothing
      serialiseToRawBytesHexText assetName `shouldBe` ""

    it "decodes an explicitly empty asset name" $ do
      assetName <- toCardanoAssetName (Just "")
      serialiseToRawBytesHexText assetName `shouldBe` ""

    it "decodes a nonempty asset name" $ do
      assetName <- toCardanoAssetName (Just "6e7574636f696e")
      serialiseToRawBytesHexText assetName `shouldBe` "6e7574636f696e"

    it "decodes binary asset names without treating them as text" $ do
      assetName <- toCardanoAssetName (Just "00ff80")
      serialiseToRawBytesHexText assetName `shouldBe` "00ff80"

    it "decodes a 32-byte asset name" $ do
      let nameHex = T.replicate 64 "f"
      assetName <- toCardanoAssetName (Just nameHex)
      serialiseToRawBytesHexText assetName `shouldBe` nameHex

    forM_
      [ ("odd-length asset hex", "a")
      , ("invalid asset hex", "zz")
      , ("asset name longer than 32 bytes", T.replicate 66 "f")
      ]
      $ \(caseName, nameHex) ->
        it ("rejects " <> caseName) $
          toCardanoAssetName (Just nameHex) `shouldThrow` \case
            BlockfrostClientError DeserialiseError{} -> True
            _ -> False

  describe "projectFromFileWithBaseUrl" $ do
    let withProjectFile :: String -> (FilePath -> IO a) -> IO a
        withProjectFile content action =
          withSystemTempFile "blockfrost-project.txt" $ \path h -> do
            hPutStr h content
            hClose h
            action path

    it "sends a blockfrost.io project file whole as the project id" $
      withProjectFile "preprod0123456789abcdef0123456789abcdef\n" $ \path -> do
        project <- Blockfrost.projectFromFileWithBaseUrl "https://cardano-preprod.blockfrost.io" path
        project
          `shouldBe` Client.Project
            (Client.CustomURL "https://cardano-preprod.blockfrost.io")
            "preprod0123456789abcdef0123456789abcdef"

    it "uses the whole file content as project id" $
      withProjectFile "  a-project-id-that-is-longer-than-thirty-two-characters\n" $ \path -> do
        project <- Blockfrost.projectFromFileWithBaseUrl "https://example.org" path
        project
          `shouldBe` Client.Project
            (Client.CustomURL "https://example.org")
            "a-project-id-that-is-longer-than-thirty-two-characters"

    it "rejects an empty project file" $
      withProjectFile "\n" $ \path ->
        Blockfrost.projectFromFileWithBaseUrl "https://example.org" path
          `shouldThrow` \(_ :: IOException) -> True

  describe "rate-limit monitoring" $ do
    it "counts every HTTP 429 including the response that exhausts retries" $ do
      responses <- newIORef (0 :: Int)
      let onRateLimit = modifyIORef' responses (+ 1)
          action :: Client.BlockfrostClientT IO ()
          action = Client.BlockfrostClientT $ ExceptT $ pure $ Left Client.BlockfrostUsageLimitReached
      Blockfrost.runBlockfrostMWithObserver onRateLimit retry (Client.Project Client.Localhost "unused") action
        `shouldThrow` \case
          BlockfrostRateLimited -> True
          _ -> False
      readIORef responses `shouldReturn` 4

    it "counts rate limits without counting the eventual successful response" $ do
      responses <- newIORef (0 :: Int)
      attempts <- newIORef (0 :: Int)
      let onRateLimit = modifyIORef' responses (+ 1)
          action = Client.BlockfrostClientT $ ExceptT $ liftIO $ do
            n <- atomicModifyIORef' attempts $ \previous -> (previous + 1, previous)
            pure $ if n < 2 then Left Client.BlockfrostUsageLimitReached else Right ()
      Blockfrost.runBlockfrostMWithObserver onRateLimit retry (Client.Project Client.Localhost "unused") action
      readIORef responses `shouldReturn` 2
      readIORef attempts `shouldReturn` 3

  describe "isRetryable" $ do
    it "treats DecodeError as non-retryable" $ do
      isRetryable (DecodeError "some decode error") `shouldBe` False

    it "treats BlockfrostError as retryable" $ do
      isRetryable (BlockfrostError "some API error") `shouldBe` True

    it "treats BlockfrostRateLimited as retryable" $ do
      isRetryable BlockfrostRateLimited `shouldBe` True

  describe "retryOnBlockfrostError" $ do
    it "retries on transient APIBlockfrostError and eventually succeeds" $ do
      attemptsRef <- newIORef (0 :: Int)
      result <-
        retryOnBlockfrostError (nullTracer :: Tracer IO CardanoChainLog) retry $ const $ do
          attempts <- readIORef attemptsRef
          writeIORef attemptsRef (attempts + 1)
          if attempts < 2
            then throwIO $ BlockfrostError "transient error"
            else pure ("success" :: Text)
      result `shouldBe` "success"
      finalAttempts <- readIORef attemptsRef
      finalAttempts `shouldBe` 3

    it "gives up after max retries" $ do
      attemptsRef <- newIORef (0 :: Int)
      let action = do
            modifyIORef attemptsRef (+ 1)
            throwIO $ BlockfrostError "persistent error"
      retryOnBlockfrostError (nullTracer :: Tracer IO CardanoChainLog) retry (const action)
        `shouldThrow` \case
          BlockfrostError{} -> True
          _ -> False
      finalAttempts <- readIORef attemptsRef
      finalAttempts `shouldBe` 4

    it "retries on HTTP error (BlockfrostError Text) and eventually succeeds" $ do
      attemptsRef <- newIORef (0 :: Int)
      result <-
        retryOnBlockfrostError (nullTracer :: Tracer IO CardanoChainLog) retry $ const $ do
          attempts <- readIORef attemptsRef
          modifyIORef attemptsRef (+ 1)
          if attempts < 2
            then throwIO $ BlockfrostError "HTTP 403 Forbidden"
            else pure ("success" :: Text)
      result `shouldBe` "success"
      finalAttempts <- readIORef attemptsRef
      finalAttempts `shouldBe` 3

    it "gives up after max retries on persistent HTTP error" $ do
      attemptsRef <- newIORef (0 :: Int)
      let action = do
            modifyIORef attemptsRef (+ 1)
            throwIO $ BlockfrostError "HTTP 403 Forbidden"
      retryOnBlockfrostError (nullTracer :: Tracer IO CardanoChainLog) retry (const action)
        `shouldThrow` \case
          BlockfrostError _ -> True
          _ -> False
      finalAttempts <- readIORef attemptsRef
      finalAttempts `shouldBe` 4

    it "does not retry on BlockfrostClientError" $ do
      attemptsRef <- newIORef (0 :: Int)
      let action = do
            modifyIORef attemptsRef (+ 1)
            throwIO $ BlockfrostClientError ByronAddressNotSupported
      retryOnBlockfrostError (nullTracer :: Tracer IO CardanoChainLog) retry (const action)
        `shouldThrow` \case
          BlockfrostClientError{} -> True
          _ -> False
      finalAttempts <- readIORef attemptsRef
      finalAttempts `shouldBe` 1

  describe "memoizeIO" $ do
    it "runs the action only once" $ do
      calls <- newIORef (0 :: Int)
      var <- newTVarIO Nothing
      results <-
        replicateM 5 $
          memoizeIO var $ do
            modifyIORef' calls (+ 1)
            pure ("genesis" :: Text)
      results `shouldBe` replicate 5 "genesis"
      readIORef calls `shouldReturn` 1

    it "does not run the action when the cache is already filled" $ do
      calls <- newIORef (0 :: Int)
      var <- newTVarIO (Just ("cached" :: Text))
      result <- memoizeIO var (modifyIORef' calls (+ 1) $> "fresh")
      result `shouldBe` "cached"
      readIORef calls `shouldReturn` 0

  describe "blockfrostSubmissionClient" $
    it "reports submission failures immediately and keeps serving the queue" $
      failAfter 5 $ do
        queue <- newLabelledTQueueIO "test-submission-queue"
        calls <- newIORef (0 :: Int)
        let submit _tx = do
              n <- atomicModifyIORef' calls $ \c -> (c + 1, c)
              pure $
                if n == 0
                  then Left "submission failed"
                  else Right (TxHash "deadbeef")
        tx1 <- generate arbitrary
        tx2 <- generate arbitrary
        withAsyncLabelled ("blockfrost-submit", blockfrostSubmissionClient (nullTracer :: Tracer IO CardanoChainLog) submit queue) $ \_ -> do
          res1 <- postViaQueue queue tx1
          res1 `shouldSatisfy` isJust
          res2 <- postViaQueue queue tx2
          res2 `shouldSatisfy` isNothing
 where
  postViaQueue :: forall m a b. MonadLabelledSTM m => TQueue m (a, TMVar m b) -> a -> m b
  postViaQueue queue tx = do
    response <- atomically $ do
      r <- newLabelledEmptyTMVar "test-response"
      writeTQueue queue (tx, r)
      pure r
    atomically $ takeTMVar response
