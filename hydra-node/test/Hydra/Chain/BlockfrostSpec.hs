module Hydra.Chain.BlockfrostSpec where

import Hydra.Prelude
import Test.Hspec

import Blockfrost.Client qualified as Client
import Cardano.Api qualified as Api
import Cardano.Ledger.Api qualified as Ledger
import Control.Concurrent.Class.MonadSTM (newTVarIO, takeTMVar, writeTQueue)
import Control.Exception (IOException)
import Control.Lens ((.~))
import Control.Retry (RetryAction (..), RetryPolicyM, limitRetries)
import Control.Tracer (nullTracer)
import Control.Tracer.JSON (Tracer)
import Data.Aeson qualified as Aeson
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Sequence.Strict qualified as StrictSeq
import Data.Text qualified as T
import Hydra.Cardano.Api (serialiseToRawBytesHexText)
import Hydra.Cardano.Api qualified as Cardano
import Hydra.Chain.Blockfrost (blockfrostSubmissionClient, cachedProtocolVersion, decodeBlock, memoizeIO, newBlockReader, retryOnBlockfrostError)
import Hydra.Chain.Blockfrost.Client (APIBlockfrostError (..), BlockfrostException (..), TxHash (..), isRetryable, toCardanoAssetName)
import Hydra.Chain.Blockfrost.Client qualified as Blockfrost
import Hydra.Chain.Direct.Handlers (CardanoChainLog)
import Hydra.Ledger.Cardano (BlockTransactions (..), l1TxId, upgradeOutput)
import Network.HTTP.Types (hContentType, status200, status429, status500)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.IO (hClose, hPutStr)
import System.IO.Temp (withSystemTempFile)
import Test.Hydra.Prelude (failAfter)
import Test.Hydra.Tx.Gen (genTxOutAdaOnly)
import Test.QuickCheck (arbitrary, generate)

retry :: RetryPolicyM IO
retry = limitRetries 3

spec :: Spec
spec = do
  describe "block transactions" $ do
    let tx = Cardano.fromLedgerTx @Api.ConwayEra $ Ledger.mkBasicTx Ledger.mkBasicTxBody
        txHash = TxHash $ serialiseToRawBytesHexText $ Cardano.getTxId $ Cardano.getTxBody tx
        hex = encodeBase16 $ Cardano.serialiseToCBOR tx
        cbor = Client.TransactionCBOR hex
        row = Client.TxHashCBOR (txHash, cbor)
        decodeFailure = \case
          err@DecodeError{} -> not $ isRetryable err
          _ -> False

    it "retries a partial block without parsing V4 cost models or refetching the epoch" $ do
      let respond :: Int -> Wai.Request -> Wai.Response
          respond n req
            | List.lookup "project_id" (Wai.requestHeaders req) /= Just "stub" = stubServerError
            | otherwise = case (n, Wai.pathInfo req) of
                (0, ["api", "v0", "epochs", "20", "parameters"]) ->
                  json "{\"epoch\":20,\"protocol_major_ver\":12,\"cost_models_raw\":{\"PlutusV4\":[1]}}"
                (1, ["api", "v0", "blocks", "abc", "txs", "cbor"]) -> json "[]"
                (_, ["api", "v0", "blocks", "abc", "txs", "cbor"]) -> json $ Aeson.encode [Aeson.object ["tx_hash" Aeson..= txHash, "cbor" Aeson..= hex]]
                _ -> stubServerError
          json = Wai.responseLBS status200 [(hContentType, "application/json")]
          incomplete = \case
            err@(IncompleteBlock (Client.BlockHash "abc") 1 0) -> isRetryable err
            _ -> False
      withStubRequests respond $ \prj requests -> do
        readBlock <- newBlockReader (Blockfrost.runBlockfrostM prj)
        readBlock providerBlock `shouldThrow` incomplete
        DijkstraTransactions [decoded] <- readBlock providerBlock
        l1TxId decoded `shouldBe` l1TxId tx
        requests `shouldReturn` 3

    it "rejects parameters for a different epoch before fetching transactions" $ do
      let mismatch = Wai.responseLBS status200 [(hContentType, "application/json")] "{\"epoch\":21,\"protocol_major_ver\":12}"
      withStubApi (const mismatch) $ \prj requests -> do
        readBlock <- newBlockReader (Blockfrost.runBlockfrostM prj)
        readBlock providerBlock `shouldThrow` providerDecodeError
        requests `shouldReturn` 1

    it "uses the block era when identical CBOR decodes in both eras" $ do
      ConwayTransactions [original] <- decodeBlock 11 (pure [row])
      original `shouldBe` tx
      DijkstraTransactions [upgraded] <- decodeBlock 12 (pure [row])
      l1TxId upgraded `shouldBe` l1TxId original

    it "preserves a Dijkstra-only reference script and its transaction ID" $ do
      output <- generate $ genTxOutAdaOnly =<< arbitrary
      let Api.TxOut addr value datum _ = upgradeOutput output
          script = Api.PlutusScript Api.PlutusScriptV4 (Api.PlutusScriptSerialised "script")
          ref = Api.ReferenceScript Api.babbageBasedEra (Api.toScriptInAnyLang script)
          out = Cardano.toLedgerTxOut $ Api.TxOut addr value datum ref
          body = Ledger.mkBasicTxBody & Ledger.outputsTxBodyL .~ StrictSeq.singleton out
          original = Cardano.fromLedgerTx @Api.DijkstraEra $ Ledger.mkBasicTx body
          payload = Client.TransactionCBOR $ encodeBase16 $ Cardano.serialiseToCBOR original
          Cardano.TxIn expected _ = Cardano.mkTxIn original 0
          entry = Client.TxHashCBOR (TxHash $ serialiseToRawBytesHexText expected, payload)
      DijkstraTransactions [decoded] <- decodeBlock 12 (pure [entry])
      decoded `shouldBe` original
      l1TxId decoded `shouldBe` expected
      decodeBlock 11 (pure [entry]) `shouldThrow` decodeFailure

    it "rejects corrupt or mismatched data without retrying" $ do
      forM_ [11, 12] $ \major -> do
        forM_ ["zz", "ff"] $ \bad ->
          decodeBlock major (pure [Client.TxHashCBOR (txHash, Client.TransactionCBOR bad)]) `shouldThrow` decodeFailure
        let wrong = TxHash (T.replicate 64 "0")
        decodeBlock major (pure [Client.TxHashCBOR (wrong, cbor)]) `shouldThrow` decodeFailure

    it "skips earlier blocks and rejects unknown versions before fetching transactions" $ do
      let unexpected :: IO [Client.TxHashCBOR]
          unexpected = fail "Unexpected fetch"
      NoTransactions <- decodeBlock 8 unexpected
      decodeBlock 99 unexpected `shouldThrow` decodeFailure

    it "looks up the historical epoch once and refreshes on change in either direction" $ do
      calls <- newIORef []
      versionFor <- cachedProtocolVersion $ \epoch -> do
        modifyIORef' calls (<> [epoch])
        pure $ if epoch == Client.Epoch 20 then 12 else 11
      traverse (versionFor . Client.Epoch) [19, 19, 20, 20, 19] `shouldReturn` [11, 11, 12, 12, 11]
      readIORef calls `shouldReturn` map Client.Epoch [19, 20, 19]

  describe "provider identifiers" $ do
    forM_ [-1, 65536, 2 ^ (64 :: Int)] $ \index ->
      it ("rejects output index " <> show index) $
        Blockfrost.toCardanoTxIn (T.replicate 64 "0") index `shouldThrow` providerDecodeError
    it "rejects malformed transaction hashes" $
      Blockfrost.toCardanoTxIn "bad" 0 `shouldThrow` providerDecodeError
    it "decodes the same stake pool from Blockfrost Bech32 and raw hex IDs" $ do
      let poolId = "pool1pu5jlj4q9w9jlxeu370a3c9myx47md5j5m2str0naunn2q3lkdy"
          poolHash = "0f292fcaa02b8b2f9b3c8f9fd8e0bb21abedb692a6d5058df3ef2735"
      forM_ [poolId, poolHash] $ \identifier ->
        serialiseToRawBytesHexText <$> Blockfrost.toCardanoPoolId (Client.PoolId identifier) `shouldReturn` poolHash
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
    it "counts every HTTP 429 including the response that exhausts retries" $
      failAfter 10 $
        withStubApi (const stubTooManyRequests) $ \prj _ -> do
          responses <- newIORef (0 :: Int)
          let onRateLimit = modifyIORef' responses (+ 1)
          Blockfrost.runBlockfrostMWithObserver onRateLimit retry prj Client.getHealth
            `shouldThrow` \case
              BlockfrostRateLimited -> True
              _ -> False
          readIORef responses `shouldReturn` 4

    it "counts rate limits without counting the eventual successful response" $
      failAfter 10 $
        withStubApi (\n -> if n < 2 then stubTooManyRequests else stubHealthy) $ \prj requestCount -> do
          responses <- newIORef (0 :: Int)
          let onRateLimit = modifyIORef' responses (+ 1)
          Blockfrost.runBlockfrostMWithObserver onRateLimit retry prj Client.getHealth
            `shouldReturn` Client.Healthy True
          readIORef responses `shouldReturn` 2
          requestCount `shouldReturn` 3

  describe "request retries" $ do
    it "does not replay successful requests when a later request returns HTTP 429" $
      failAfter 10 $
        withStubApi (\n -> if n == 1 then stubTooManyRequests else stubHealthy) $ \prj requestCount -> do
          Blockfrost.runBlockfrostMWith retry prj (Client.getHealth >> Client.getHealth)
            `shouldReturn` Client.Healthy True
          requestCount `shouldReturn` 3

    it "retries HTTP 429 before returning an error to tryError" $
      failAfter 10 $
        withStubApi (\n -> if n == 0 then stubTooManyRequests else stubHealthy) $ \prj requestCount -> do
          Blockfrost.runBlockfrostMWith retry prj (Client.tryError Client.getHealth)
            `shouldReturn` Right (Client.Healthy True)
          requestCount `shouldReturn` 2

    it "does not retry HTTP 429 with blockfrost-client's policy" $
      Blockfrost.requestRetryAction Client.BlockfrostUsageLimitReached `shouldBe` DontRetry

    it "returns HTTP 429 at once for the caller's policy to retry" $
      failAfter 10 $
        withStubApi (const stubTooManyRequests) $ \prj requestCount -> do
          Blockfrost.runBlockfrostMWith retry prj Client.getHealth
            `shouldThrow` \case
              BlockfrostRateLimited -> True
              _ -> False
          requestCount `shouldReturn` 4

    it "retries a server error within the request" $
      failAfter 10 $
        withStubApi (\n -> if n == 0 then stubServerError else stubHealthy) $ \prj requestCount -> do
          Blockfrost.runBlockfrostMWith retry prj Client.getHealth
            `shouldReturn` Client.Healthy True
          requestCount `shouldReturn` 2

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

-- | Serve a Blockfrost API stub on a free local port. The n-th request,
-- counting from 0, gets @respondTo n@. The action receives the project for the
-- stub and a reader of the number of requests served.
withStubApi :: (Int -> Wai.Response) -> (Client.Project -> IO Int -> IO a) -> IO a
withStubApi respondTo = withStubRequests (const . respondTo)

withStubRequests :: (Int -> Wai.Request -> Wai.Response) -> (Client.Project -> IO Int -> IO a) -> IO a
withStubRequests respondTo action = do
  served <- newIORef (0 :: Int)
  let app :: Wai.Application
      app req sendResponse = do
        n <- atomicModifyIORef' served $ \previous -> (previous + 1, previous)
        sendResponse (respondTo n req)
  Warp.testWithApplication (pure app) $ \port ->
    action (Client.Project (Client.CustomURL $ "http://127.0.0.1:" <> show port) "stub") (readIORef served)

stubTooManyRequests :: Wai.Response
stubTooManyRequests = Wai.responseLBS status429 [] ""

stubServerError :: Wai.Response
stubServerError = Wai.responseLBS status500 [] ""

stubHealthy :: Wai.Response
stubHealthy = Wai.responseLBS status200 [(hContentType, "application/json")] "{\"is_healthy\":true}"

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
  IncompleteBlock{} -> False
  MissingBlockNo{} -> False
  MissingBlockSlot{} -> False
  BlockfrostRateLimited -> False
  MissingNextBlockHash{} -> False
  NotEnoughBlockConfirmations{} -> False

providerBlock :: Client.Block
providerBlock =
  Client.Block
    { Client._blockTime = 0
    , Client._blockHeight = Just 42
    , Client._blockHash = Client.BlockHash "abc"
    , Client._blockSlot = Just $ Client.Slot 100
    , Client._blockEpoch = Just $ Client.Epoch 20
    , Client._blockEpochSlot = Nothing
    , Client._blockSlotLeader = "pool"
    , Client._blockSize = 100
    , Client._blockTxCount = 1
    , Client._blockOutput = Nothing
    , Client._blockFees = Nothing
    , Client._blockBlockVrf = Nothing
    , Client._blockOpCert = Nothing
    , Client._blockOpCertCounter = Nothing
    , Client._blockPreviousBlock = Nothing
    , Client._blockNextBlock = Nothing
    , Client._blockConfirmations = 10
    }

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
