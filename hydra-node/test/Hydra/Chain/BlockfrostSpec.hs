module Hydra.Chain.BlockfrostSpec where

import Hydra.Prelude
import Test.Hspec

import Blockfrost.Client qualified as Client
import Control.Concurrent.Class.MonadSTM (newTVarIO, takeTMVar, writeTQueue)
import Control.Retry (RetryPolicyM, limitRetries)
import Control.Tracer (nullTracer)
import Control.Tracer.JSON (Tracer)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Hydra.Cardano.Api (serialiseToRawBytesHexText)
import Hydra.Chain.Blockfrost (blockfrostSubmissionClient, memoizeIO, retryOnBlockfrostError)
import Hydra.Chain.Blockfrost.Client (APIBlockfrostError (..), BlockfrostException (..), TxHash (..), isRetryable, toCardanoAssetName)
import Hydra.Chain.Blockfrost.Client qualified as Blockfrost
import Hydra.Chain.Direct.Handlers (CardanoChainLog)
import Test.Hydra.Prelude (failAfter)
import Test.Hydra.Tx.Gen ()
import Test.QuickCheck (arbitrary, generate)

retry :: RetryPolicyM IO
retry = limitRetries 3

spec :: Spec
spec = do
  describe "provider identifiers" $ do
    forM_ [-1, 65536, 2 ^ (64 :: Int)] $ \index ->
      it ("rejects output index " <> show index) $
        Blockfrost.toCardanoTxIn (T.replicate 64 "0") index `shouldThrow` providerDecodeError
    it "rejects malformed transaction hashes" $
      Blockfrost.toCardanoTxIn "bad" 0 `shouldThrow` providerDecodeError
    it "rejects malformed stake pool hashes" $
      Blockfrost.toCardanoPoolId (Client.PoolId "bad") `shouldThrow` providerDecodeError

  describe "provider numeric fields" $ do
    it "rejects malformed genesis settings at conversion"
      $ forM_
        [ providerGenesis{Client._genesisSecurityParam = 0}
        , providerGenesis{Client._genesisSecurityParam = -1}
        , providerGenesis{Client._genesisNetworkMagic = 2 ^ (32 :: Int)}
        , providerGenesis{Client._genesisEpochLength = 0}
        , providerGenesis{Client._genesisSlotLength = 0}
        , providerGenesis{Client._genesisActiveSlotsCoefficient = 2}
        ]
      $ \genesis -> void (Blockfrost.toCardanoGenesisParameters genesis) `shouldThrow` providerDecodeError
    it "rejects unsupported and overflowing cost models" $ do
      void (Blockfrost.toCardanoCostModels $ Client.CostModelsRaw $ Map.singleton Client.Timelock []) `shouldThrow` providerDecodeError
      void (Blockfrost.toCardanoCostModels $ Client.CostModelsRaw $ Map.singleton Client.PlutusV3 [2 ^ (64 :: Int)]) `shouldThrow` providerDecodeError
    forM_ [-1, 2 ^ (32 :: Int), 2 ^ (64 :: Int)] $ \magic ->
      it ("rejects invalid network magic " <> show magic) $
        Blockfrost.toCardanoNetworkId magic `shouldThrow` providerDecodeError
    it "rejects negative and overflowing unsigned values before narrowing" $ do
      (Blockfrost.nonNegativeProviderInteger "size" (-1) :: IO Word64) `shouldThrow` providerDecodeError
      (Blockfrost.nonNegativeProviderInteger "size" (2 ^ (64 :: Int)) :: IO Word64) `shouldThrow` providerDecodeError
    it "keeps large non-negative Naturals without narrowing" $
      (Blockfrost.nonNegativeProviderInteger "count" (2 ^ (80 :: Int)) :: IO Natural) `shouldReturn` 2 ^ (80 :: Int)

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

providerDecodeError :: APIBlockfrostError -> Bool
providerDecodeError = \case
  BlockfrostClientError exception -> case exception of
    DeserialiseError{} -> True
    TimeoutOnUTxO{} -> False
    NoUTxOFound{} -> False
    FailedToDecodeAddress{} -> False
    ByronAddressNotSupported -> False
    FailedUTxOForHash{} -> False
    FailedEraHistory -> False
  BlockfrostError{} -> False
  DecodeError{} -> False
  MissingBlockNo{} -> False
  MissingBlockSlot{} -> False
  BlockfrostRateLimited -> False
  MissingNextBlockHash{} -> False
  NotEnoughBlockConfirmations{} -> False

providerGenesis :: Client.Genesis
providerGenesis =
  Client.Genesis
    { Client._genesisActiveSlotsCoefficient = 0.05
    , Client._genesisUpdateQuorum = 5
    , Client._genesisMaxLovelaceSupply = 45000000000000000
    , Client._genesisNetworkMagic = 42
    , Client._genesisEpochLength = 432000
    , Client._genesisSystemStart = 0
    , Client._genesisSlotsPerKesPeriod = 129600
    , Client._genesisSlotLength = 1
    , Client._genesisMaxKesEvolutions = 62
    , Client._genesisSecurityParam = 2160
    }
