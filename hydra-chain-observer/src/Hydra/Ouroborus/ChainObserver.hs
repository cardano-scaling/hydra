{-# LANGUAGE DuplicateRecordFields #-}

module Hydra.Ouroborus.ChainObserver where

import Hydra.Prelude

import Control.Tracer.JSON (Tracer, traceWith)
import Hydra.Cardano.Api (
  BlockHeader (BlockHeader),
  BlockInMode (..),
  CardanoEra (..),
  ChainPoint,
  ChainSyncClient,
  ChainTip,
  ConsensusModeParams (..),
  EpochSlots (..),
  LocalChainSyncClient (..),
  LocalNodeClientProtocols (..),
  LocalNodeConnectInfo (..),
  NetworkId,
  SocketPath,
  connectToLocalNode,
  getBlockHeader,
  getBlockTxs,
  getChainPoint,
 )
import Hydra.Chain.CardanoClient (queryTip)
import Hydra.ChainObserver.NodeClient (
  ChainObserverLog (..),
  NodeClient (..),
  ObserverHandler,
  ObserverState,
  initialObserverState,
  observeBlock,
 )
import Hydra.ChainObserver.VersionRegistry (KnownVersion)
import Hydra.Ledger.Cardano (BlockTransactions (..))
import Ouroboros.Network.Protocol.ChainSync.Client (
  ChainSyncClient (..),
  ClientStIdle (..),
  ClientStIntersect (..),
  ClientStNext (..),
 )

ouroborusClient ::
  Tracer IO ChainObserverLog ->
  [KnownVersion] ->
  SocketPath ->
  NetworkId ->
  NodeClient IO
ouroborusClient tracer knownVersions nodeSocket networkId =
  NodeClient
    { follow = \startChainFrom observerHandler -> do
        traceWith tracer ConnectingToNode{nodeSocket, networkId}
        let connection = connectInfo nodeSocket networkId
        chainPoint <- case startChainFrom of
          Nothing -> queryTip connection
          Just x -> pure x
        traceWith tracer StartObservingFrom{chainPoint}
        connectToLocalNode
          connection
          (clientProtocols tracer knownVersions networkId (chainPoint :| []) observerHandler)
    , networkId
    }

type BlockType :: Type
type BlockType = BlockInMode

connectInfo :: SocketPath -> NetworkId -> LocalNodeConnectInfo
connectInfo nodeSocket networkId =
  LocalNodeConnectInfo
    { -- REVIEW: This was 432000 before, but all usages in the
      -- cardano-node repository are using this value. This is only
      -- relevant for the Byron era.
      localConsensusModeParams = CardanoModeParams (EpochSlots 21600)
    , localNodeNetworkId = networkId
    , localNodeSocketPath = nodeSocket
    }

clientProtocols ::
  Tracer IO ChainObserverLog ->
  [KnownVersion] ->
  NetworkId ->
  NonEmpty ChainPoint ->
  ObserverHandler IO ->
  LocalNodeClientProtocols BlockType ChainPoint ChainTip slot tx txid txerr query IO
clientProtocols tracer knownVersions networkId prefix observerHandler =
  LocalNodeClientProtocols
    { localChainSyncClient = LocalChainSyncClient $ chainSyncClient tracer knownVersions networkId prefix observerHandler
    , localTxSubmissionClient = Nothing
    , localStateQueryClient = Nothing
    , localTxMonitoringClient = Nothing
    }

-- | Thrown when the user-provided custom points of intersection are unknown to
-- the local node. This may happen if users shut down their node quickly after
-- starting them and hold on not-so-stable points of the chain. When they turn
-- the node back on, those points may no longer exist on the network if a fork
-- with deeper roots has been adopted in the meantime.
type IntersectionNotFoundException :: Type
newtype IntersectionNotFoundException = IntersectionNotFound {requestedPoints :: NonEmpty ChainPoint}
  deriving stock (Show)

instance Exception IntersectionNotFoundException

-- | Fetch all blocks via chain sync and trace their contents.
chainSyncClient ::
  forall m.
  MonadThrow m =>
  Tracer m ChainObserverLog ->
  [KnownVersion] ->
  NetworkId ->
  NonEmpty ChainPoint ->
  ObserverHandler m ->
  ChainSyncClient BlockType ChainPoint ChainTip m ()
chainSyncClient tracer knownVersions networkId prefix observerHandler =
  ChainSyncClient $
    pure $
      SendMsgFindIntersect (toList prefix) clientStIntersect
 where
  clientStIntersect :: ClientStIntersect BlockType ChainPoint ChainTip m ()
  clientStIntersect =
    ClientStIntersect
      { recvMsgIntersectFound = \_ _ ->
          ChainSyncClient (pure $ clientStIdle initialObserverState)
      , recvMsgIntersectNotFound = \_ ->
          ChainSyncClient $ throwIO (IntersectionNotFound prefix)
      }

  clientStIdle :: ObserverState -> ClientStIdle BlockType ChainPoint ChainTip m ()
  clientStIdle !utxo = SendMsgRequestNext (pure ()) (clientStNext utxo)

  clientStNext :: ObserverState -> ClientStNext BlockType ChainPoint ChainTip m ()
  clientStNext utxo =
    ClientStNext
      { recvMsgRollForward = \(BlockInMode era block) _tip -> ChainSyncClient $ do
          let header@(BlockHeader _ _ blockNo) = getBlockHeader block
              txs = case era of
                ConwayEra -> ConwayTransactions $ getBlockTxs block
                DijkstraEra -> DijkstraTransactions $ getBlockTxs block
                BabbageEra -> NoTransactions
                AlonzoEra -> NoTransactions
                MaryEra -> NoTransactions
                AllegraEra -> NoTransactions
                ShelleyEra -> NoTransactions
                ByronEra -> NoTransactions
          let point = getChainPoint header
          next <- observeBlock tracer knownVersions networkId observerHandler point blockNo utxo txs
          pure $ clientStIdle next
      , recvMsgRollBackward = \point _tip -> ChainSyncClient $ do
          traceWith tracer Rollback{point}
          pure $ clientStIdle utxo
      }
