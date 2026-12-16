{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}

module Hydra.API.Server where

import Hydra.Prelude hiding (catMaybes, map, mapM_, seq, state)

import Cardano.Ledger.Core (PParams)
import Conduit (mapM_C, runConduitRes, (.|))
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM.TChan (newBroadcastTChanIO, writeTChan)
import Control.Exception (IOException)
import Control.Tracer.JSON (Tracer, traceWith)
import Data.Conduit.List (catMaybes, mapAccum)
import Data.EventSource (EventSink (..), EventSource (..), mkEventSink)
import Data.Map.Strict qualified as Map
import Hydra.API.APIServerLog (APIServerLog (..))
import Hydra.API.ClientInput (ClientInput)
import Hydra.API.HTTPServer (httpApp)
import Hydra.API.Projection (Projection (..), mkProjection)
import Hydra.API.ServerOutput (
  ClientMessage,
  CommitInfo (..),
  NetworkInfo (..),
  ServerOutput (..),
  TimedServerOutput (..),
  fanoutProgressMode,
 )
import Hydra.API.ServerOutputFilter (
  ServerOutputFilter,
 )
import Hydra.API.WSServer (wsApp)
import Hydra.Cardano.Api (LedgerEra)
import Hydra.Chain (Chain (..))
import Hydra.Chain.ChainState (ChainStateType, IsChainState)
import Hydra.Chain.Direct.State ()
import Hydra.Config (renderConfig)
import Hydra.HeadLogic (
  CoordinatedHeadState (..),
  HeadState (..),
  OpenState (..),
  SeenSnapshot (..),
 )
import Hydra.HeadLogic.Outcome qualified as StateChanged
import Hydra.HeadLogic.Snapshot.Cached qualified as Cached
import Hydra.HeadLogic.State.Node qualified as NodeMachine
import Hydra.HeadLogic.StateEvent (StateEvent (..))
import Hydra.Network (IP, PortNumber, StallReason)
import Hydra.Node.ApiTransactionTimeout (ApiTransactionTimeout)
import Hydra.Node.Environment (Environment)
import Hydra.Node.State (Deposit (..), NodeState (..), initNodeState, pendingDeposits, requireFreshChainObservation)
import Hydra.Options (RunOptions)
import Hydra.Tx (IsTx (..), Party, Snapshot, txId, utxoFromTx)
import Network.HTTP.Types (status500)
import Network.Socket (Socket)
import Network.Wai (responseLBS)
import Network.Wai.Handler.Warp (
  defaultSettings,
  runSettings,
  runSettingsSocket,
  setBeforeMainLoop,
  setHost,
  setOnException,
  setOnExceptionResponse,
  setPort,
  setTimeout,
 )
import Network.Wai.Handler.WarpTLS (runTLS, runTLSSocket, tlsSettings)
import Network.Wai.Handler.WebSockets (websocketsOr)
import Network.Wai.Middleware.Cors (simpleCors)
import Network.WebSockets (
  defaultConnectionOptions,
 )

-- | Handle to provide a means for sending server outputs to clients.
newtype Server tx m = Server
  { sendMessage :: ClientMessage tx -> m ()
  -- ^ Send some output to all connected clients.
  }

data APIServerConfig = APIServerConfig
  { host :: IP
  , port :: PortNumber
  , tlsCertPath :: Maybe FilePath
  , tlsKeyPath :: Maybe FilePath
  , apiTransactionTimeout :: ApiTransactionTimeout
  , listenSocket :: Maybe Socket
  -- ^ Serve on this already-bound socket instead of binding 'port'. The node
  -- binds its own (see 'Hydra.Node.Run'); tests pass a socket they allocated
  -- so that the port cannot be taken in the gap between picking it and
  -- binding it. 'host' and 'port' are still used for logging and for the
  -- 'RunServerException' context.
  }

withAPIServer ::
  forall tx.
  IsChainState tx =>
  APIServerConfig ->
  RunOptions ->
  Environment ->
  Party ->
  EventSource (StateEvent tx) IO ->
  Tracer IO APIServerLog ->
  ChainStateType tx ->
  Chain tx IO ->
  PParams LedgerEra ->
  ServerOutputFilter tx ->
  -- | Why the node's outbound messages are backing up, if they are, see
  -- 'Hydra.API.ServerOutput.NetworkInfo'.
  IO (Maybe StallReason) ->
  (Server tx IO -> ClientInput tx -> IO ()) ->
  ((EventSink (StateEvent tx) IO, Server tx IO) -> IO ()) ->
  IO ()
withAPIServer config runOptions env party eventSource tracer initialChainState chain pparams serverOutputFilter broadcastStall callback action =
  handle onIOException $ do
    responseChannel <- newBroadcastTChanIO
    let server = Server{sendMessage = atomically . writeTChan responseChannel . Right}
        handleInput = callback server
    -- Initialize our read models from stored events
    -- NOTE: we do not keep the stored events around in memory
    -- Retain the typed owners across events; expose their ordinary state view
    -- to readers. Checkpoints replace the runtime through the same step function.
    nodeRuntimeP <- mkProjection "nodeStateP" (NodeMachine.start $ initNodeState initialChainState) NodeMachine.step
    let nodeStateP = nodeRuntimeP{getLatest = NodeMachine.currentState <$> getLatest nodeRuntimeP}
    -- XXX: We never subscribe to changes of commitInfoP et al directly so a
    -- single read model and normal functions mapping from HeadState ->
    -- CommitInfo etc. would suffice and are less fragile
    commitInfoP <- mkProjection "commitInfoP" CannotCommit projectCommitInfo
    networkInfoP <-
      mkProjection
        "networkInfoP"
        NetworkInfo{networkConnected = False, broadcastStall = Nothing, peersInfo = mempty}
        projectNetworkInfo
    -- Track seen snapshots across the event stream history so that SnapshotConfirmed
    -- events (which may omit the snapshot) can be reconstructed for clients.
    let historyTimedOutputs =
          sourceEvents
            .| void (mapAccum (\ev mSn -> (updateSeenSnapshot mSn (stateChanged ev), mkTimedServerOutputFromStateEvent mSn ev)) Nothing)
            .| catMaybes
    _ <-
      runConduitRes $
        sourceEvents
          .| mapM_C
            ( \StateEvent{stateChanged} ->
                lift $ atomically $ do
                  update nodeStateP stateChanged
                  update commitInfoP stateChanged
                  update networkInfoP stateChanged
            )
    -- Show the same startup sync status as the node processing commands.
    atomically $ do
      restored <- getLatest nodeStateP
      update nodeStateP $ StateChanged.Checkpoint $ requireFreshChainObservation restored
    (notifyServerRunning, waitForServerRunning) <- setupServerNotification

    let serverSettings =
          defaultSettings
            & setHost (fromString $ show host)
            & setPort (fromIntegral port)
            & setTimeout 180
            & setOnException (\_ e -> traceWith tracer $ APIConnectionError{reason = show e})
            & setOnExceptionResponse (responseLBS status500 [] . show)
            & setBeforeMainLoop notifyServerRunning
    raceLabelled_
      ( "api-server"
      , do
          traceWith tracer (APIServerStarted port)
          startServer serverSettings
            . simpleCors
            $ websocketsOr
              defaultConnectionOptions
              (wsApp env party tracer chain historyTimedOutputs handleInput nodeStateP networkInfoP broadcastStall responseChannel serverOutputFilter)
              ( httpApp
                  tracer
                  (renderConfig runOptions)
                  chain
                  env
                  pparams
                  (atomically $ getLatest nodeStateP)
                  (atomically $ getLatest commitInfoP)
                  -- Pending deposits are served from the full 'NodeState'
                  -- aggregate: it is the only read model that handles rollback
                  -- semantics (a rewound 'ChainRolledBack' resurfaces or drops
                  -- deposits), so a bespoke projection would diverge from the
                  -- node state after any rollback.
                  (Map.keys . pendingDeposits <$> atomically (getLatest nodeStateP))
                  handleInput
                  (apiTransactionTimeout config)
                  responseChannel
              )
      )
      ( "api-server-eventsink"
      , do
          waitForServerRunning
          action
            ( mkEventSink
                ( \event@StateEvent{stateChanged} -> do
                    -- Read the currently-seen snapshot BEFORE updating projections
                    mSeenSnapshot <- atomically $ seenSnapshotOf <$> getLatest nodeStateP
                    -- Update our read models
                    atomically $ do
                      update nodeStateP stateChanged
                      update commitInfoP stateChanged
                      update networkInfoP stateChanged
                    -- Send to the client if it maps to a server output
                    case mkTimedServerOutputFromStateEvent mSeenSnapshot event of
                      Nothing -> pure ()
                      Just timedOutput -> do
                        atomically $ writeTChan responseChannel (Left timedOutput)
                )
            , server
            )
      )
 where
  APIServerConfig{host, port, tlsCertPath, tlsKeyPath, listenSocket} = config

  EventSource{sourceEvents} = eventSource

  startServer settings app =
    case (tlsCertPath, tlsKeyPath) of
      (Just cert, Just key) ->
        case listenSocket of
          Just sock -> runTLSSocket (tlsSettings cert key) settings sock app
          Nothing -> runTLS (tlsSettings cert key) settings app
      -- TODO: better error handling
      (Just _, Nothing) ->
        die "TLS certificate provided without key"
      (Nothing, Just _) ->
        die "TLS key provided without certificate"
      _ ->
        case listenSocket of
          Just sock -> runSettingsSocket settings sock app
          Nothing -> runSettings settings app

  onIOException ioException =
    throwIO
      RunServerException
        { ioException
        , host
        , port
        }

-- | An 'IOException' with more 'IP' and 'PortNumber' added as context.
data RunServerException = RunServerException
  { ioException :: IOException
  , host :: IP
  , port :: PortNumber
  }
  deriving stock (Show)

instance Exception RunServerException

type NotifyServerRunning = IO ()

type WaitForServer = IO ()

-- | Setup notification and waiter to ensure that something only runs after the
-- server is actually listening.
setupServerNotification :: IO (NotifyServerRunning, WaitForServer)
setupServerNotification = do
  mv <- newEmptyMVar
  pure (putMVar mv (), takeMVar mv)

-- | Defines the subset of 'StateEvent' that should be sent as 'TimedServerOutput' to clients.
-- The 'Maybe (Snapshot tx)' argument carries the snapshot currently being confirmed
-- (from the preceding 'SnapshotRequested' event), needed to reconstruct
-- 'SnapshotConfirmed' outputs when 'snapshot' is absent from the event.
mkTimedServerOutputFromStateEvent :: IsChainState tx => Maybe (Snapshot tx) -> StateEvent tx -> Maybe (TimedServerOutput tx)
mkTimedServerOutputFromStateEvent mSeenSnapshot event =
  case mapStateChangedToServerOutput stateChanged of
    Nothing -> Nothing
    Just output ->
      Just $ TimedServerOutput{output, time, seq = fromIntegral eventId}
 where
  StateEvent{eventId, time, stateChanged} = event

  mapStateChangedToServerOutput = \case
    StateChanged.HeadOpened{..} -> Just HeadIsOpen{..}
    StateChanged.HeadClosed{..} -> Just HeadIsClosed{..}
    StateChanged.HeadContested{..} -> Just HeadIsContested{..}
    StateChanged.HeadIsReadyToFanout{..} -> Just ReadyToFanout{..}
    StateChanged.HeadFannedOut{headId, finalizedOutputs} -> Just HeadIsFinalized{headId, finalizedUTxO = finalizedOutputs}
    StateChanged.HeadPartialFannedOut{headId, distributedOutputs, remainingOutputs, mode} ->
      Just HeadPartiallyFannedOut{headId, distributedUTxO = distributedOutputs, remainingUTxO = remainingOutputs, fanoutMode = fanoutProgressMode mode}
    StateChanged.HeadFanoutInitiated{} -> Nothing
    StateChanged.HeadPartialFanoutSelected{} -> Nothing
    StateChanged.HeadFanoutReverted{} -> Nothing
    StateChanged.TransactionAppliedToLocalUTxO{..} -> Just TxValid{headId, transactionId = txId tx}
    StateChanged.TxInvalid{..} -> Just $ TxInvalid{..}
    StateChanged.SnapshotConfirmed{headId, snapshot = mSnapshot, signatures} ->
      case mSnapshot <|> mSeenSnapshot of
        Just snapshot -> Just SnapshotConfirmed{headId, snapshot, signatures}
        Nothing -> Nothing
    StateChanged.IgnoredHeadInitializing{..} -> Just IgnoredHeadInitializing{..}
    StateChanged.DecommitRecorded{headId, decommitTx} ->
      Just DecommitRequested{headId, decommitTx, utxoToDecommit = utxoFromTx decommitTx}
    StateChanged.DecommitInvalid{..} -> Just DecommitInvalid{..}
    StateChanged.DecommitApproved{..} -> Just DecommitApproved{..}
    StateChanged.DecommitFinalized{..} -> Just DecommitFinalized{..}
    StateChanged.DepositRecorded{..} -> Just CommitRecorded{headId, utxoToCommit = deposited, pendingDeposit = depositTxId, deadline}
    StateChanged.DepositActivated{depositTxId, chainTime, deposit = Deposit{..}} -> Just DepositActivated{..}
    StateChanged.DepositExpired{depositTxId, chainTime, deposit = Deposit{..}} -> Just DepositExpired{..}
    StateChanged.DepositRecovered{..} -> Just CommitRecovered{headId, recoveredTxId = depositTxId, recoveredUTxO = recovered}
    StateChanged.CommitApproved{..} -> Just CommitApproved{..}
    StateChanged.CommitFinalized{..} -> Just CommitFinalized{..}
    StateChanged.NetworkConnected -> Just NetworkConnected
    StateChanged.NetworkDisconnected -> Just NetworkDisconnected
    StateChanged.NetworkVersionMismatch{..} -> Just NetworkVersionMismatch{..}
    StateChanged.NetworkClusterIDMismatch{..} -> Just NetworkClusterIDMismatch{..}
    StateChanged.NetworkBroadcastStalled{..} -> Just NetworkBroadcastStalled{..}
    StateChanged.NetworkBroadcastResumed -> Just NetworkBroadcastResumed
    StateChanged.PeerConnected{..} -> Just PeerConnected{..}
    StateChanged.PeerDisconnected{..} -> Just PeerDisconnected{..}
    StateChanged.HeadPolicyBound{} -> Nothing
    StateChanged.TransactionReceived{} -> Nothing
    StateChanged.SnapshotRequested{} -> Nothing
    StateChanged.SnapshotRequestDecided{} -> Nothing
    StateChanged.PartySignedSnapshot{} -> Nothing
    StateChanged.ChainRolledBack{} -> Nothing
    StateChanged.TickObserved{} -> Nothing
    StateChanged.LocalStateCleared{..} -> Just SnapshotSideLoaded{..}
    StateChanged.Checkpoint{state} -> Just $ EventLogRotated state
    StateChanged.NodeUnsynced{..} -> Just NodeUnsynced{..}
    StateChanged.NodeSynced{..} -> Just NodeSynced{..}

-- | Advance the seen-snapshot state as events are processed sequentially.
updateSeenSnapshot :: Maybe (Snapshot tx) -> StateChanged.StateChanged tx -> Maybe (Snapshot tx)
updateSeenSnapshot _ (StateChanged.SnapshotRequested{requestedSnapshot}) = Just requestedSnapshot
updateSeenSnapshot _ StateChanged.SnapshotConfirmed{} = Nothing
updateSeenSnapshot mSn _ = mSn

-- | Extract the snapshot currently in 'SeenSnapshot' from a 'NodeState', if any.
seenSnapshotOf :: NodeState tx -> Maybe (Snapshot tx)
seenSnapshotOf ns = case headState ns of
  Open OpenState{coordinatedHeadState = CoordinatedHeadState{seenSnapshot = SeenSnapshot cached _}} -> Just $ Cached.snapshot cached
  _ -> Nothing

-- | Projection to obtain 'CommitInfo' needed to draft commit transactions.
-- NOTE: We only project 'HeadId' when the Head is 'Open' since that is when
-- deposits can be made.
projectCommitInfo :: CommitInfo -> StateChanged.StateChanged tx -> CommitInfo
projectCommitInfo commitInfo = \case
  StateChanged.Checkpoint state ->
    case headState state of
      Open OpenState{headId} -> IncrementalCommit headId
      _ -> CannotCommit
  StateChanged.HeadOpened{headId} -> IncrementalCommit headId
  StateChanged.HeadClosed{} -> CannotCommit
  _other -> commitInfo

projectNetworkInfo :: NetworkInfo -> StateChanged.StateChanged tx -> NetworkInfo
projectNetworkInfo networkInfo = \case
  StateChanged.NetworkConnected ->
    networkInfo{networkConnected = True}
  StateChanged.NetworkDisconnected ->
    networkInfo{networkConnected = False, peersInfo = mempty}
  StateChanged.PeerConnected{peer} ->
    networkInfo{peersInfo = Map.insert peer True (peersInfo networkInfo)}
  StateChanged.PeerDisconnected{peer} ->
    networkInfo{peersInfo = Map.insert peer False (peersInfo networkInfo)}
  _other -> networkInfo
