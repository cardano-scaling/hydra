{-# LANGUAGE DuplicateRecordFields #-}

-- | Chain component implementation which uses directly the Node-to-Client
-- protocols to submit "hand-rolled" transactions.
module Hydra.Chain.Direct (
  NetworkMagic (NetworkMagic),
  module Hydra.Chain.Direct,
) where

import Hydra.Prelude

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Control.Concurrent.Class.MonadSTM (
  putTMVar,
  readTQueue,
  takeTMVar,
  writeTQueue,
 )
import Control.Exception (IOException)
import Control.Tracer.JSON (Tracer, traceWith)
import Data.Set qualified as Set
import Data.Text qualified as T
import Hydra.Cardano.Api (
  BlockInMode (..),
  CardanoEra (..),
  ChainPoint (..),
  ChainTip,
  ConsensusModeParams (..),
  EpochSlots (..),
  LocalChainSyncClient (..),
  LocalNodeClientProtocols (..),
  LocalNodeConnectInfo (..),
  NetworkId,
  SocketPath,
  Tx,
  TxInMode (..),
  TxValidationErrorInCardanoMode,
  chainTipToChainPoint,
  connectToLocalNode,
  getBlockHeader,
  getBlockTxs,
 )
import Hydra.Cardano.Api qualified as Cardano
import Hydra.Chain (
  ChainComponent,
  ChainStateHistory (..),
  PostTxError (..),
  prefixOf,
 )
import Hydra.Chain.Backend (ChainBackend (..), L1Parameters (..))
import Hydra.Chain.CardanoClient qualified as CardanoClient
import Hydra.Chain.Direct.Handlers (
  CardanoChainLog (..),
  ChainSyncHandler,
  L1Tx (..),
  StartingDecision (..),
  Submission (..),
  SubmissionResult (..),
  chainSyncHandler,
  mkChain,
  newLocalChainState,
  onRollBackward,
  onRollForward,
  submissionError,
  submissionId,
  submitSigned,
 )
import Hydra.Chain.Direct.State (ChainContext (..))
import Hydra.Chain.Direct.TimeHandle (newCachedTimeHandle, queryTimeHandle)
import Hydra.Chain.Direct.Wallet (TinyWallet (..))
import Hydra.Chain.ScriptRegistry qualified as ScriptRegistry
import Hydra.Ledger.Cardano (compatibleUTxO)
import Hydra.Options (CardanoChainConfig (..), DirectOptions (..))
import Ouroboros.Network.Magic (NetworkMagic (..))
import Ouroboros.Network.Protocol.ChainSync.Client (
  ChainSyncClient (..),
  ClientStIdle (..),
  ClientStIntersect (..),
  ClientStNext (..),
 )
import Ouroboros.Network.Protocol.LocalTxSubmission.Client (
  LocalTxClientStIdle (..),
  LocalTxSubmissionClient (..),
  SubmitResult (..),
 )
import Text.Printf (printf)

newtype DirectBackend a = DirectBackend (ReaderT DirectOptions IO a)
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadThrow
    , MonadCatch
    )

runDirectBackend :: DirectOptions -> DirectBackend a -> IO a
runDirectBackend opts (DirectBackend m) = runReaderT m opts

instance ChainBackend DirectBackend where
  queryGenesisParameters = withNodeConn $ \ci ->
    CardanoClient.queryGenesisParameters ci CardanoClient.QueryTip

  queryScriptRegistry = ScriptRegistry.queryScriptRegistry $ \inputs -> withNodeConn $ \ci ->
    CardanoClient.queryL1UTxO ci CardanoClient.QueryTip (Api.QueryUTxOByTxIn $ Set.fromList inputs)
      >>= compatibleOutputs

  queryWalletUTxO address = withNodeConn $ \ci -> do
    (point, outputs) <- CardanoClient.queryL1WalletUTxO ci CardanoClient.QueryTip address
    (point,) <$> compatibleOutputs outputs

  queryNetworkId = DirectBackend $ do
    DirectOptions{networkId} <- ask
    pure networkId

  queryTip = withNodeConn CardanoClient.queryTip

  queryUTxO addresses = withNodeConn $ \ci ->
    CardanoClient.queryUTxO ci CardanoClient.QueryTip addresses

  queryUTxOByTxIn txins = withNodeConn $ \ci ->
    CardanoClient.queryUTxOByTxIn ci CardanoClient.QueryTip txins

  queryEraHistory queryPoint = withNodeConn $ \ci ->
    CardanoClient.queryEraHistory ci queryPoint

  querySystemStart queryPoint = withNodeConn $ \ci ->
    CardanoClient.querySystemStart ci queryPoint

  queryProtocolParameters queryPoint = withNodeConn $ \ci ->
    CardanoClient.queryProtocolParameters ci queryPoint

  queryPostingParameters = withNodeConn $ \ci ->
    CardanoClient.queryL1ProtocolParameters ci CardanoClient.QueryTip >>= \case
      Api.InAnyShelleyBasedEra Api.ShelleyBasedEraConway (Api.LedgerProtocolParameters pp) -> pure $ ConwayParameters pp
      Api.InAnyShelleyBasedEra Api.ShelleyBasedEraDijkstra (Api.LedgerProtocolParameters pp) -> pure $ DijkstraParameters pp
      Api.InAnyShelleyBasedEra era _ ->
        throwIO $ CardanoClient.QueryProtocolParamsEraNotSupported (Api.AnyCardanoEra $ Api.toCardanoEra era)

  queryStakePools queryPoint = withNodeConn $ \ci ->
    CardanoClient.queryStakePools ci queryPoint

  queryUTxOFor queryPoint vk = withNodeConn $ \ci ->
    CardanoClient.queryUTxOFor ci queryPoint vk

  submitTransaction tx = withNodeConn $ \ci ->
    CardanoClient.submitTransaction ci tx

  awaitTransaction tx _ = withNodeConn $ \ci ->
    CardanoClient.awaitTransaction ci tx

  getBlockTime = withNodeConn $ \ci ->
    CardanoClient.queryBlockTime ci CardanoClient.QueryTip

compatibleOutputs :: Api.InAnyShelleyBasedEra Api.UTxO -> IO Cardano.UTxO
compatibleOutputs = \case
  Api.InAnyShelleyBasedEra Api.ShelleyBasedEraDijkstra outputs -> pure $ compatibleUTxO outputs
  other -> CardanoClient.requireConway other

withNodeConn :: (LocalNodeConnectInfo -> IO a) -> DirectBackend a
withNodeConn f = DirectBackend $ do
  DirectOptions{networkId, nodeSocket} <- ask
  liftIO $ f (CardanoClient.localNodeConnectInfo networkId nodeSocket)

withDirectChain ::
  DirectOptions ->
  Tracer IO CardanoChainLog ->
  CardanoChainConfig ->
  ChainContext ->
  TinyWallet IO ->
  -- | Chain state loaded from persistence.
  ChainStateHistory Tx ->
  ChainComponent Tx IO a
withDirectChain opts tracer config ctx wallet chainStateHistory callback action = do
  -- Known points on chain as loaded from persistence.
  let persistedPoints = prefixOf chainStateHistory

  -- Select a prefix chain from which to start synchronizing
  let (startFromPrefix, startingDecision) =
        -- Only use start chain from if its more recent than persisted points.
        case startChainFrom of
          Just sc
            | sc > head persistedPoints -> (sc :| [], FromProvided sc)
            | otherwise -> (persistedPoints, FromPersisted (head persistedPoints) True)
          _ -> (persistedPoints, FromPersisted (head persistedPoints) False)

  -- Use the tip if we would otherwise start at the genesis (it can't be a good choice).
  (prefix, startingDecision') <-
    case head startFromPrefix of
      ChainPointAtGenesis -> do
        tip <- runDirectBackend opts queryTip
        pure (tip :| [], FromTip tip)
      _ -> pure (startFromPrefix, startingDecision)

  traceWith tracer $ StartingChainDecision startingDecision'
  let getTimeHandle = runDirectBackend opts queryTimeHandle
  cachedTimeHandle <- newCachedTimeHandle (runDirectBackend opts)
  localChainState <- newLocalChainState chainStateHistory
  queue <- newLabelledTQueueIO "direct-chain-queue"
  let chainHandle =
        mkChain
          tracer
          getTimeHandle
          wallet
          ctx
          depositPeriod
          localChainState
          Submission
            { submitUserTx = submitUserSigned queue
            , submitNodeTx = submitTx queue
            }

  let handler = chainSyncHandler tracer callback cachedTimeHandle ctx localChainState
  res <-
    raceLabelled
      ( "direct-chain-connection"
      , handle onIOException $ do
          connectToLocalNode
            (connectInfo networkId nodeSocket)
            (clientProtocols prefix queue handler)
      )
      ("direct-chain-chain-handle", action chainHandle)
  case res of
    Left () -> error "'connectTo' cannot terminate but did?"
    Right a -> pure a
 where
  DirectOptions{networkId, nodeSocket} = opts
  CardanoChainConfig{startChainFrom, depositPeriod} = config

  connectInfo networkId' nodeSocket' =
    LocalNodeConnectInfo
      { -- REVIEW: This was 432000 before, but all usages in the
        -- cardano-node repository are using this value. This is only
        -- relevant for the Byron era.
        localConsensusModeParams = CardanoModeParams (EpochSlots 21600)
      , localNodeNetworkId = networkId'
      , localNodeSocketPath = nodeSocket'
      }

  clientProtocols prefix queue handler =
    LocalNodeClientProtocols
      { localChainSyncClient = LocalChainSyncClient $ chainSyncClient handler wallet prefix
      , localTxSubmissionClient = Just $ txSubmissionClient tracer (runDirectBackend opts getBlockTime) queue
      , localStateQueryClient = Nothing
      , localTxMonitoringClient = Nothing
      }

  submitUserSigned queue signed = do
    let query = CardanoClient.runQuery (connectInfo networkId nodeSocket) CardanoClient.QueryTip Api.QueryCurrentEra
        reject :: forall e. Show e => e -> IO Api.AnyCardanoEra
        reject err = throwIO $ FailedToPostTx (show err) signed
    era <-
      query
        `catch` (reject @CardanoClient.QueryException)
        `catch` (reject @IOException)
    submitSigned era (submitTx queue) signed

  submitTx :: SubmissionQueue IO -> L1Tx -> IO SubmissionResult
  submitTx queue tx = do
    response <- atomically $ do
      response <- newLabelledEmptyTMVar "direct-chain-submit-tx-response"
      writeTQueue queue (tx, response)
      return response
    atomically $ takeTMVar response

  onIOException :: IOException -> IO ()
  onIOException ioException =
    throwIO $
      DirectConnectException
        { ioException
        , nodeSocket
        , networkId
        }

data DirectConnectException = DirectConnectException
  { ioException :: IOException
  , nodeSocket :: SocketPath
  , networkId :: NetworkId
  }
  deriving stock (Show)

instance Exception DirectConnectException

-- | Thrown when the user-provided custom points of intersection are unknown to
-- the local node. This may happen if users shut down their node quickly after
-- starting them and hold on not-so-stable points of the chain. When they turn
-- the node back on, those points may no longer exist on the network if a fork
-- with deeper roots has been adopted in the meantime.
newtype IntersectionNotFoundException = IntersectionNotFound
  { requestedPoints :: NonEmpty ChainPoint
  }
  deriving newtype (Show)

instance Exception IntersectionNotFoundException where
  displayException (IntersectionNotFound points) =
    printf
      "None of the requested intersection points %s were found on the local node.\n\
      \Requested points (newest first):\n\
      \%s\n\
      \This may happen if the points are too recent and the node has not yet \
      \synchronized that far, or if they are too old and have been pruned \
      \from the local node. Please try again with a different points."
      requestedPoints
   where
    requestedPoints :: String
    requestedPoints = T.unpack $ T.unlines (fmap show (toList points))

newtype EraNotSupportedException
  = EraNotSupportedAnymore {otherEraName :: Text}
  deriving stock (Show)

instance Exception EraNotSupportedException where
  displayException = \case
    EraNotSupportedAnymore{otherEraName} ->
      printf
        "Received blocks from an unsupported earlier era (%s). \
        \Please wait for your cardano-node to be fully synchronized."
        otherEraName

-- | The block type used in the node-to-client protocols.
type BlockType = BlockInMode

chainSyncClient ::
  forall m.
  (MonadSTM m, MonadThrow m) =>
  ChainSyncHandler m ->
  TinyWallet m ->
  NonEmpty ChainPoint ->
  ChainSyncClient BlockType ChainPoint ChainTip m ()
chainSyncClient handler wallet prefix =
  ChainSyncClient $
    pure $
      SendMsgFindIntersect
        (toList prefix)
        ( clientStIntersect
            (\_ -> throwIO (IntersectionNotFound prefix))
        )
 where
  clientStIntersect ::
    (ChainPoint -> m (ClientStIdle BlockType ChainPoint ChainTip m ())) ->
    ClientStIntersect BlockType ChainPoint ChainTip m ()
  clientStIntersect onIntersectionNotFound =
    ClientStIntersect
      { recvMsgIntersectFound = \_ _ ->
          ChainSyncClient (pure clientStIdle)
      , recvMsgIntersectNotFound =
          ChainSyncClient . onIntersectionNotFound . chainTipToChainPoint
      }

  clientStIdle :: ClientStIdle BlockType ChainPoint ChainTip m ()
  clientStIdle = SendMsgRequestNext (pure ()) clientStNext

  rollForward :: Exp.IsEra era => Api.Block era -> m (ClientStIdle BlockType ChainPoint ChainTip m ())
  rollForward block = do
    let header = getBlockHeader block
        txs = getBlockTxs block
    update wallet header txs
    onRollForward handler header txs
    pure clientStIdle

  clientStNext :: ClientStNext BlockType ChainPoint ChainTip m ()
  clientStNext =
    ClientStNext
      { recvMsgRollForward = \blockInMode _tip -> ChainSyncClient $ do
          case blockInMode of
            BlockInMode ConwayEra block -> rollForward block
            BlockInMode DijkstraEra block -> rollForward block
            BlockInMode era@BabbageEra _ -> throwIO $ EraNotSupportedAnymore{otherEraName = show era}
            BlockInMode era@AlonzoEra _ -> throwIO $ EraNotSupportedAnymore{otherEraName = show era}
            BlockInMode era@AllegraEra _ -> throwIO $ EraNotSupportedAnymore{otherEraName = show era}
            BlockInMode era@MaryEra _ -> throwIO $ EraNotSupportedAnymore{otherEraName = show era}
            BlockInMode era@ShelleyEra _ -> throwIO $ EraNotSupportedAnymore{otherEraName = show era}
            BlockInMode era@ByronEra _ -> throwIO $ EraNotSupportedAnymore{otherEraName = show era}
      , recvMsgRollBackward = \point _tip -> ChainSyncClient $ do
          -- Re-initialize the tiny wallet
          reset wallet
          -- Rollback main chain sync handler
          onRollBackward handler point
          pure clientStIdle
      }

type SubmissionQueue m = TQueue m (L1Tx, TMVar m SubmissionResult)

txSubmissionClient ::
  forall m.
  (MonadSTM m, MonadDelay m) =>
  Tracer m CardanoChainLog ->
  -- | Action returning the chain's average block time (seconds), used to size
  -- the delay before reporting 'PostTxError' so the observing side has a chance
  -- to process a competing transaction.
  m NominalDiffTime ->
  SubmissionQueue m ->
  LocalTxSubmissionClient TxInMode TxValidationErrorInCardanoMode m ()
txSubmissionClient tracer queryBlockTime queue =
  LocalTxSubmissionClient clientStIdle
 where
  clientStIdle :: m (LocalTxClientStIdle TxInMode TxValidationErrorInCardanoMode m ())
  clientStIdle = do
    (tx, response) <- atomically $ readTQueue queue
    let txId = submissionId tx
        inMode = case tx of
          ConwayTx signed -> TxInMode Api.ShelleyBasedEraConway signed
          DijkstraTx signed -> TxInMode Api.ShelleyBasedEraDijkstra signed
    traceWith tracer PostingTx{txId}
    pure $ SendMsgSubmitTx inMode $ \reply -> do
      result <- case reply of
        SubmitSuccess -> do
          traceWith tracer PostedTx{txId}
          pure Accepted
        SubmitFail err -> do
          let failure = submissionError tx (show err)
          case failure of
            FailedToPostTx{failingTx} -> traceWith tracer PostingFailed{tx = failingTx, postTxError = failure}
            _ -> traceWith tracer $ DijkstraPostingFailed txId (show err)
          case err of
            Api.TxValidationEraMismatch{} -> pure $ RebuildRequired failure
            Api.TxValidationErrorInCardanoMode{} -> do
              -- Give chain sync time to observe a competing transaction.
              blockTime <- queryBlockTime
              threadDelay (realToFrac blockTime)
              pure $ Rejected failure
      atomically $ putTMVar response result
      clientStIdle
