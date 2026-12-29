module Hydra.Chain.Blockfrost where

import Hydra.Prelude

import Blockfrost.Client qualified as BlockfrostAPI
import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.Binary.Version (getVersion)
import Conduit (MonadUnliftIO)
import Control.Concurrent.Class.MonadSTM (putTMVar, readTQueue, readTVarIO, takeTMVar, writeTQueue, writeTVar)
import Control.Exception (IOException)
import Control.Monad.Catch (Handler (Handler))
import Control.Monad.Catch qualified as Catch
import Control.Retry (RetryPolicyM, RetryStatus (..), constantDelay, recovering, retrying)
import Control.Tracer.JSON (Tracer, traceWith)
import Data.ByteString.Base16 qualified as Base16
import Data.Set qualified as Set
import Data.Text qualified as T
import Hydra.Cardano.Api (
  BlockHeader (..),
  ChainPoint (..),
  Hash,
  NetworkId,
  SlotNo (..),
  Tx,
  deserialiseFromCBOR,
  getTxBody,
  getTxId,
  serialiseToRawBytes,
  serialiseToRawBytesHexText,
 )
import Hydra.Chain (ChainComponent, ChainStateHistory, PostTxError (..), prefixOf)
import Hydra.Chain.Backend (ChainBackend (..))
import Hydra.Chain.Blockfrost.Client (APIBlockfrostError (..), blockfrostRetryPolicy, isRetryable, submissionRetryPolicy)
import Hydra.Chain.Blockfrost.Client qualified as Blockfrost
import Hydra.Chain.CardanoClient qualified as CardanoClient
import Hydra.Chain.Direct.Handlers (
  CardanoChainLog (..),
  ChainSyncHandler (..),
  chainSyncHandler,
  conwaySubmission,
  mkChain,
  newLocalChainState,
 )
import Hydra.Chain.Direct.State (ChainContext)
import Hydra.Chain.Direct.TimeHandle (newCachedTimeHandle, queryTimeHandle)
import Hydra.Chain.Direct.Wallet (TinyWallet (..))
import Hydra.Ledger.Cardano (BlockTransactions (..), l1TxId)
import Hydra.Options (BlockfrostOptions (..), CardanoChainConfig (..))

newtype BlockfrostBackend a = BlockfrostBackend (ReaderT BlockfrostEnv IO a)
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadThrow
    , MonadCatch
    )

data BlockfrostEnv = BlockfrostEnv
  { project :: Blockfrost.Project
  , genesisVar :: TVar IO (Maybe Blockfrost.Genesis)
  , onRateLimit :: IO ()
  }

newBlockfrostEnv :: BlockfrostOptions -> IO BlockfrostEnv
newBlockfrostEnv = newBlockfrostEnvWithObserver (pure ())

newBlockfrostEnvWithObserver :: IO () -> BlockfrostOptions -> IO BlockfrostEnv
newBlockfrostEnvWithObserver onRateLimit BlockfrostOptions{projectPath, baseUrl} =
  BlockfrostEnv <$> Blockfrost.projectFromFileWithBaseUrl baseUrl projectPath <*> newLabelledTVarIO "blockfrost-genesis-cache" Nothing <*> pure onRateLimit

runBlockfrostBackend :: BlockfrostOptions -> BlockfrostBackend a -> IO a
runBlockfrostBackend = runBlockfrostBackendWithObserver (pure ())

runBlockfrostBackendWithObserver :: IO () -> BlockfrostOptions -> BlockfrostBackend a -> IO a
runBlockfrostBackendWithObserver onRateLimit opts action = newBlockfrostEnvWithObserver onRateLimit opts >>= (`runBlockfrostBackendWith` action)

runBlockfrostBackendWith :: BlockfrostEnv -> BlockfrostBackend a -> IO a
runBlockfrostBackendWith env (BlockfrostBackend m) = runReaderT m env

-- | Return the cached value or run the action once and store its result.
-- Concurrent callers may run the action more than once (last write wins),
-- which is safe for immutable values.
memoizeIO :: TVar IO (Maybe a) -> IO a -> IO a
memoizeIO var action = do
  memoized <- readTVarIO var
  case memoized of
    Nothing -> do
      result <- action
      atomically $ writeTVar var (Just result)
      pure result
    Just d -> pure d

cachedGenesis :: BlockfrostBackend Blockfrost.Genesis
cachedGenesis = BlockfrostBackend $ do
  BlockfrostEnv{project, genesisVar, onRateLimit} <- ask
  liftIO $ memoizeIO genesisVar $ Blockfrost.runBlockfrostMWithObserver onRateLimit blockfrostRetryPolicy project Blockfrost.queryGenesisParameters

instance ChainBackend BlockfrostBackend where
  queryGenesisParameters = cachedGenesis >>= Blockfrost.toCardanoGenesisParameters

  queryScriptRegistry txIds = withNetworkId $ \networkId ->
    Blockfrost.queryScriptRegistry networkId txIds

  queryNetworkId = cachedGenesis >>= Blockfrost.toCardanoNetworkId . Blockfrost._genesisNetworkMagic

  queryTip = runQuery Blockfrost.queryTip

  queryUTxO addresses = withNetworkId $ \networkId ->
    Blockfrost.queryUTxO networkId addresses

  queryUTxOByTxIn txins = withNetworkId $ \networkId ->
    Blockfrost.queryUTxOByTxIn networkId txins

  queryEraHistory _ = runQuery Blockfrost.queryEraHistory

  querySystemStart _ = Blockfrost.toCardanoSystemStart <$> cachedGenesis

  queryProtocolParameters _ = runQuery Blockfrost.queryProtocolParameters

  queryStakePools _ = runQuery Blockfrost.queryStakePools

  queryUTxOFor _ vk = withNetworkId $ \networkId ->
    Blockfrost.queryUTxOFor networkId vk

  submitTransaction tx = void . runQuery $ Blockfrost.submitTransaction tx

  awaitTransaction tx vk = withNetworkId $ \networkId ->
    Blockfrost.awaitTransaction networkId tx vk

  getBlockTime = do
    Blockfrost.Genesis{_genesisActiveSlotsCoefficient, _genesisSlotLength} <- cachedGenesis
    pure $ CardanoClient.computeBlockTime (fromInteger _genesisSlotLength) _genesisActiveSlotsCoefficient

-- | Run a Blockfrost client action with the backend's project.
runQuery :: Blockfrost.BlockfrostClientT IO a -> BlockfrostBackend a
runQuery action = BlockfrostBackend $ do
  BlockfrostEnv{project, onRateLimit} <- ask
  liftIO $ Blockfrost.runBlockfrostMWithObserver onRateLimit blockfrostRetryPolicy project action

-- | Run a Blockfrost client action that needs the (cached) network id.
withNetworkId :: (NetworkId -> Blockfrost.BlockfrostClientT IO a) -> BlockfrostBackend a
withNetworkId action = do
  networkId <- queryNetworkId
  runQuery (action networkId)

withBlockfrostChain ::
  BlockfrostEnv ->
  Tracer IO CardanoChainLog ->
  CardanoChainConfig ->
  ChainContext ->
  TinyWallet IO ->
  -- | Chain state loaded from persistence.
  ChainStateHistory Tx ->
  ChainComponent Tx IO a
withBlockfrostChain initialEnv tracer config ctx wallet chainStateHistory callback action = do
  -- Known points on chain as loaded from persistence.
  let persistedPoints = prefixOf chainStateHistory

  -- Select a prefix chain from which to start synchronizing
  let startFromPrefix =
        -- Only use start chain from if its more recent than persisted points.
        case startChainFrom of
          Just sc
            | sc > head persistedPoints -> sc :| []
            | otherwise -> persistedPoints -- TODO: should warn the user about this
          _ -> persistedPoints

  -- Use the tip if we would otherwise start at the genesis (it can't be a good choice).
  prefix <-
    case head startFromPrefix of
      ChainPointAtGenesis -> runBlockfrostBackendWith env queryTip <&> (:| [])
      _ -> pure startFromPrefix

  let getTimeHandle = runBlockfrostBackendWith env queryTimeHandle
  cachedTimeHandle <- newCachedTimeHandle (runBlockfrostBackendWith env)
  localChainState <- newLocalChainState chainStateHistory
  queue <- newLabelledTQueueIO "blockfrost-chain-queue"
  let chainHandle =
        mkChain
          tracer
          getTimeHandle
          wallet
          ctx
          depositPeriod
          localChainState
          (conwaySubmission $ submitTx queue)

  let handler = chainSyncHandler tracer callback cachedTimeHandle ctx localChainState
  let getGenesis = liftIO (runBlockfrostBackendWith env cachedGenesis)
  res <-
    raceLabelled
      ( "blockfrost-chain-connection"
      , handle onIOException $ do
          blockfrostChain tracer queue project getGenesis prefix handler wallet
      )
      ("blockfrost-chain-handle", action chainHandle)
  case res of
    Left () -> error "'connectTo' cannot terminate but did?"
    Right a -> pure a
 where
  env = initialEnv{onRateLimit = traceWith tracer BlockfrostRateLimit}
  BlockfrostEnv{project} = env
  CardanoChainConfig{startChainFrom, depositPeriod} = config

  submitTx :: TQueue IO (Tx, TMVar IO (Maybe (PostTxError Tx))) -> Tx -> IO ()
  submitTx queue tx = do
    response <- atomically $ do
      response <- newLabelledEmptyTMVar "blockfrost-chain-submit-tx-response"
      writeTQueue queue (tx, response)
      return response
    atomically (takeTMVar response)
      >>= maybe (pure ()) throwIO

  onIOException :: IOException -> IO ()
  onIOException ioException =
    throwIO $
      BlockfrostConnectException
        { ioException
        }

newtype BlockfrostConnectException = BlockfrostConnectException
  { ioException :: IOException
  }
  deriving stock (Show)

instance Exception BlockfrostConnectException

blockfrostChain ::
  (MonadUnliftIO m, MonadFail m, MonadCatch m, MonadAsync m, MonadDelay m, MonadLabelledSTM m, Catch.MonadMask m) =>
  Tracer m CardanoChainLog ->
  TQueue m (Tx, TMVar m (Maybe (PostTxError Tx))) ->
  Blockfrost.Project ->
  m Blockfrost.Genesis ->
  NonEmpty ChainPoint ->
  ChainSyncHandler m ->
  TinyWallet m ->
  m ()
blockfrostChain tracer queue prj getGenesis prefix handler wallet = do
  forever $
    raceLabelled_
      ("blockfrost-chain-follow", blockfrostChainFollow tracer prj getGenesis prefix handler wallet)
      ("blockfrost-submission", blockfrostSubmissionClient tracer (submitViaBlockfrost tracer prj) queue)

blockfrostChainFollow ::
  forall m.
  (MonadUnliftIO m, MonadFail m, MonadCatch m, MonadDelay m, MonadLabelledSTM m, Catch.MonadMask m) =>
  Tracer m CardanoChainLog ->
  Blockfrost.Project ->
  m Blockfrost.Genesis ->
  NonEmpty ChainPoint ->
  ChainSyncHandler m ->
  TinyWallet m ->
  m ()
blockfrostChainFollow tracer prj getGenesis prefix handler wallet = do
  -- Genesis query and start point resolution are wrapped in retry to survive
  -- transient HTTP errors (e.g. 403 rate limiting, connection resets).
  (blockTime, stateTVar) <-
    retryOnBlockfrostError tracer blockfrostRetryPolicy $ \_ -> do
      Blockfrost.Genesis{_genesisSlotLength, _genesisActiveSlotsCoefficient} <- getGenesis
      let blockTime :: Double = realToFrac _genesisSlotLength / realToFrac _genesisActiveSlotsCoefficient
      blockHash <- firstResolvablePointOrTip (toList prefix)
      stateTVar <- newLabelledTVarIO "blockfrost-chain-state" blockHash
      pure (blockTime, stateTVar)

  readBlock <- newBlockReader $ Blockfrost.runBlockfrostMWithObserver (traceWith tracer BlockfrostRateLimit) blockfrostRetryPolicy prj
  either throwIO pure
    =<< retrying
      (retryPolicy blockTime)
      shouldRetry
      ( \_ -> do
          pollForNewBlocks readBlock blockTime stateTVar
            `catch` \(ex :: APIBlockfrostError) ->
              pure $ Left ex
      )
 where
  shouldRetry :: x -> Either APIBlockfrostError a -> m Bool
  shouldRetry _ = \case
    Right{} -> pure False
    Left err -> do
      when (isRetryable err) $ traceWith tracer $ BlockfrostTransientError{reason = show err, retryDelay = 0}
      pure $ isRetryable err

  retryPolicy :: Double -> RetryPolicyM m
  retryPolicy blockTime' = constantDelay (truncate blockTime' * 1000 * 1000)

  -- Process every already-confirmed successor of the last processed block,
  -- then sleep one block time only once we caught up to the tip. Blocks with
  -- zero confirmations are left for a later iteration: we only ever observe
  -- blocks that have at least one successor.
  pollForNewBlocks readBlock blockTime' stateTVar = do
    current <- readTVarIO stateTVar
    blocks <-
      Blockfrost.runBlockfrostMWithObserver (traceWith tracer BlockfrostRateLimit) blockfrostRetryPolicy prj $
        BlockfrostAPI.getNextBlocks' (Right current) (BlockfrostAPI.paged maxBlockBatch 1)
    let confirmed = filter ((>= 1) . Blockfrost._blockConfirmations) blocks
    forM_ confirmed $ \block -> do
      processBlock readBlock handler wallet block
      atomically $ writeTVar stateTVar (Blockfrost._blockHash block)
    when (length blocks < maxBlockBatch) $
      threadDelay (realToFrac blockTime')
    pollForNewBlocks readBlock blockTime' stateTVar

  firstResolvablePointOrTip :: [ChainPoint] -> m Blockfrost.BlockHash
  firstResolvablePointOrTip = \case
    [] -> resolveTip
    cp : cps -> do
      res <- try (resolveChainPoint cp)
      case res of
        Right bh -> pure bh
        Left (_ :: SomeException) -> firstResolvablePointOrTip cps

  resolveTip :: m Blockfrost.BlockHash
  resolveTip = do
    (ChainPoint _ headerHash) <- Blockfrost.runBlockfrostMWithObserver (traceWith tracer BlockfrostRateLimit) blockfrostRetryPolicy prj Blockfrost.queryTip
    pure $ Blockfrost.BlockHash (decodeUtf8 . Base16.encode . serialiseToRawBytes $ headerHash)

  resolveChainPoint :: ChainPoint -> m Blockfrost.BlockHash
  resolveChainPoint = \case
    ChainPointAtGenesis -> do
      result <- liftIO $ Blockfrost.tryError $ Blockfrost.runBlockfrost prj (Blockfrost.getBlock (Left 0))
      case result of
        Right (Right (Blockfrost.Block{_blockHash = Blockfrost.BlockHash genesisBlockHash})) -> do
          pure $ Blockfrost.BlockHash genesisBlockHash
        _ -> do
          Blockfrost.Block{_blockHash = Blockfrost.BlockHash block1Hash} <-
            Blockfrost.runBlockfrostMWithObserver (traceWith tracer BlockfrostRateLimit) blockfrostRetryPolicy prj (Blockfrost.getBlock (Left 1))
          pure $ Blockfrost.BlockHash block1Hash
    ChainPoint _ headerHash ->
      pure $ Blockfrost.BlockHash (decodeUtf8 . Base16.encode . serialiseToRawBytes $ headerHash)

processBlock ::
  forall m.
  MonadThrow m =>
  (Blockfrost.Block -> m BlockTransactions) ->
  ChainSyncHandler m ->
  TinyWallet m ->
  Blockfrost.Block ->
  m ()
processBlock readBlock handler wallet block@Blockfrost.Block{_blockHash, _blockHeight, _blockSlot} = do
  blockNo <- maybe (throwIO $ MissingBlockNo _blockHash) (pure . fromInteger) _blockHeight
  blockSlot <- maybe (throwIO $ MissingBlockSlot _blockSlot) (pure . fromInteger . Blockfrost.unSlot) _blockSlot
  let Blockfrost.BlockHash blockHashText = _blockHash
      header = BlockHeader (SlotNo blockSlot) (fromString $ T.unpack blockHashText) blockNo
      forward :: Exp.IsEra era => [Api.Tx era] -> m ()
      forward txs = do
        update wallet header txs
        onRollForward handler header txs
  readBlock block >>= \case
    NoTransactions -> forward ([] :: [Tx])
    ConwayTransactions txs -> forward txs
    DijkstraTransactions txs -> forward txs

blockfrostSubmissionClient ::
  forall m.
  MonadSTM m =>
  Tracer m CardanoChainLog ->
  -- | How to submit a transaction, yielding a rendered failure reason or the
  -- transaction hash. Must not throw.
  (Tx -> m (Either Text Blockfrost.TxHash)) ->
  TQueue m (Tx, TMVar m (Maybe (PostTxError Tx))) ->
  m ()
blockfrostSubmissionClient tracer submit queue = bfClient
 where
  bfClient = do
    (tx, response) <- atomically $ readTQueue queue
    let txId = getTxId $ getTxBody tx
    traceWith tracer PostingTx{txId}
    res <- submit tx
    case res of
      Left err -> do
        let postTxError = FailedToPostTx{failureReason = err, failingTx = tx}
        traceWith tracer PostingFailed{tx, postTxError}
        atomically (putTMVar response (Just postTxError))
      Right _ -> do
        traceWith tracer PostedTx{txId}
        atomically (putTMVar response Nothing)
    bfClient

-- | Submit a transaction via Blockfrost, rendering both transport and API
-- level failures into a reason.
submitViaBlockfrost :: (MonadUnliftIO m, MonadCatch m) => Tracer m CardanoChainLog -> Blockfrost.Project -> Tx -> m (Either Text Blockfrost.TxHash)
submitViaBlockfrost tracer prj tx =
  (Right <$> Blockfrost.runBlockfrostMWithObserver (traceWith tracer BlockfrostRateLimit) submissionRetryPolicy prj (Blockfrost.submitTransaction tx))
    `catch` (\(e :: APIBlockfrostError) -> pure . Left $ show e)
    `catch` (\(e :: IOException) -> pure . Left $ show e)

toChainPoint :: Blockfrost.Block -> ChainPoint
toChainPoint Blockfrost.Block{_blockSlot, _blockHash} =
  ChainPoint slotNo headerHash
 where
  slotNo :: SlotNo
  slotNo = maybe 0 (fromInteger . Blockfrost.unSlot) _blockSlot

  headerHash :: Hash BlockHeader
  headerHash = fromString . toString $ Blockfrost.unBlockHash _blockHash

-- | Maximum number of blocks fetched per poll iteration (the Blockfrost page
-- size limit).
maxBlockBatch :: Int
maxBlockBatch = 100

retryOnBlockfrostError ::
  (MonadIO m, Catch.MonadMask m) =>
  Tracer m CardanoChainLog ->
  RetryPolicyM m ->
  (RetryStatus -> m a) ->
  m a
retryOnBlockfrostError tracer policy =
  recovering
    policy
    [ \RetryStatus{rsCumulativeDelay} -> Handler $ \(ex :: APIBlockfrostError) -> do
        traceWith tracer $ BlockfrostTransientError{reason = show ex, retryDelay = rsCumulativeDelay}
        pure (isRetryable ex)
    ]

-- * Helpers

-- | Both followers query the block's own epoch, never the latest one.
-- Cache just the last epoch for this connection, including across poll retries.
newBlockReader ::
  (MonadIO m, MonadThrow m) =>
  (forall a. Blockfrost.BlockfrostClientT IO a -> m a) ->
  m (Blockfrost.Block -> m BlockTransactions)
newBlockReader request = do
  getVersionFor <- cachedProtocolVersion (request . Blockfrost.queryEpochProtocolMajor)
  pure $ \Blockfrost.Block{_blockEpoch, _blockHash, _blockTxCount} ->
    if _blockTxCount == 0
      then pure NoTransactions
      else do
        epoch <- maybe (throwIO $ DecodeError "Missing block epoch") pure _blockEpoch
        major <- getVersionFor epoch
        let fetch = do
              rows <- request . Blockfrost.allPages $ \page ->
                Blockfrost.getBlockTxsCBOR' (Right _blockHash) page Blockfrost.def
              let count = length rows
                  hashes = Set.fromList [h | Blockfrost.TxHashCBOR (Blockfrost.TxHash h, _) <- rows]
              when (toInteger count < _blockTxCount) $
                throwIO $
                  IncompleteBlock _blockHash _blockTxCount count
              when (toInteger count > _blockTxCount || Set.size hashes /= count) $
                throwIO $
                  DecodeError "Extra or duplicate block transactions"
              pure rows
        decodeBlock major fetch

cachedProtocolVersion ::
  MonadIO m =>
  (BlockfrostAPI.Epoch -> m Integer) ->
  m (BlockfrostAPI.Epoch -> m Integer)
cachedProtocolVersion query = do
  cache <- liftIO $ newIORef Nothing
  pure $ \epoch -> do
    cached <- liftIO $ readIORef cache
    case cached of
      Just (previous, major) | previous == epoch -> pure major
      _ -> do
        major <- query epoch
        liftIO $ writeIORef cache $ Just (epoch, major)
        pure major

-- | Older blocks contain no transactions supported by the observer. Never
-- guess the era from a successful decode: the encodings overlap.
decodeBlock :: MonadThrow m => Integer -> m [Blockfrost.TxHashCBOR] -> m BlockTransactions
decodeBlock major fetch
  | major < 0 = throwIO $ DecodeError "Negative protocol version"
  | major < getVersion (Ledger.eraProtVerLow @Ledger.ConwayEra) = pure NoTransactions
  | major <= getVersion (Ledger.eraProtVerHigh @Ledger.ConwayEra) =
      ConwayTransactions <$> (fetch >>= traverse (toTx Api.AsConwayEra))
  | major >= getVersion (Ledger.eraProtVerLow @Ledger.DijkstraEra)
  , major <= getVersion (Ledger.eraProtVerHigh @Ledger.DijkstraEra) =
      DijkstraTransactions <$> (fetch >>= traverse (toTx Api.AsDijkstraEra))
  | otherwise = throwIO $ DecodeError $ "Unsupported protocol version " <> show major

toTx :: (MonadThrow m, Exp.IsEra era, Api.IsShelleyBasedEra era) => Api.AsType era -> Blockfrost.TxHashCBOR -> m (Api.Tx era)
toTx era (Blockfrost.TxHashCBOR (Blockfrost.TxHash expected, Blockfrost.TransactionCBOR txCbor)) = do
  bytes <- either (throwIO . DecodeError . ("Bad Base16 Tx CBOR: " <>)) pure $ decodeBase16 txCbor
  tx <- either (throwIO . DecodeError . ("Bad Tx CBOR: " <>) . show) pure $ deserialiseFromCBOR (Api.AsTx era) bytes
  unless (serialiseToRawBytesHexText (l1TxId tx) == expected) $
    throwIO $
      DecodeError $
        "Transaction CBOR does not match hash " <> expected
  pure tx
