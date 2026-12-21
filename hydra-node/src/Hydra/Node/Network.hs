{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}

-- | Concrete `Hydra.Network` stack used in a hydra-node.
--
-- This module provides a `withNetwork` function which is the composition of several layers in order to provide various capabilities:
--
--   * `withAuthentication` handles messages' authentication and signature verification
--   * `withEtcdNetwork` uses an 'etcd' cluster to implement reliable broadcast
--
-- The following diagram details the various types of messages each layer is
-- exchanging with its predecessors and successors.
--
-- @
--
--           ▲
--           │                        │
--       Authenticated msg           msg
--           │                        │
--           │                        │
-- ┌─────────┼────────────────────────▼──────┐
-- │                                         │
-- │               Authenticate              │
-- │                                         │
-- └─────────▲────────────────────────┼──────┘
--           │                        │
--           │                        │
--          msg                      msg
--           │                        │
-- ┌─────────┼────────────────────────▼──────┐
-- │                                         │
-- │                   Etcd                  │
-- │                                         │
-- └─────────▲────────────────────────┼──────┘
--           │                        │
--           │        (bytes)         │
--           │                        ▼
--
-- @
module Hydra.Node.Network (
  NetworkConfiguration (..),
  withNetwork,
  NetworkLog (..),
) where

import Hydra.Prelude hiding (fromList, replicate)

import Cardano.Binary (decodeFull', serialize')
import Control.Concurrent.Class.MonadSTM (check, retry, writeTVar)
import Control.Lens ((^.), (^..))
import Control.Monad.Class.MonadAsync (waitCatch)
import Control.Tracer (Tracer, traceWith)
import Crypto.Random (getRandomBytes)
import Data.Map.Strict qualified as Map
import Hydra.Network (NetworkComponent, NetworkConfiguration (..), ProtocolVersion (..))
import Hydra.Network.Authenticate (AuthLog, Authenticated, Signed (..), withAuthentication)
import Hydra.Network.Etcd (EtcdLog, catchEtcdError, withEtcdNetworkSetup)
import Hydra.Network.Message (Message)
import Hydra.Network.Policy (PolicyAgreement, PolicyAnnouncement, PolicyLog, PolicyStore (..), refreshAgreement, runPolicyAgreement)
import Hydra.Tx (IsTx, Party, deriveParty)
import Network.GRPC.Client (Connection, rpc)
import Network.GRPC.Client.StreamType.IO (biDiStreaming, nonStreaming)
import Network.GRPC.Common (NextElem (..))
import Network.GRPC.Common.Protobuf (Protobuf, defMessage, (.~))
import Network.GRPC.Etcd (KV, Watch)

-- | Starts the network layer of a node, passing configured `Network` to its continuation.
withNetwork ::
  forall tx.
  IsTx tx =>
  -- | Tracer to use for logging messages.
  Tracer IO NetworkLog ->
  -- | The network configuration
  NetworkConfiguration ->
  PolicyAgreement IO ->
  -- | Produces a `NetworkComponent` that can send `msg` and consumes `Authenticated` @msg@.
  NetworkComponent IO (Authenticated (Message tx)) (Message tx) ()
withNetwork tracer conf agreement callback action = do
  session <- encodeBase16 <$> (getRandomBytes 32 :: IO ByteString)
  policies <- newLabelledTVarIO "policy-declarations" Nothing
  let participants = deriveParty signingKey : otherParties
      monitor conn = runPolicyAgreement (contramap PolicyAgreement tracer) signingKey session agreement (policyStore conn policies)
      invalidate = atomically $ do
        writeTVar policies Nothing
        refreshAgreement agreement
      setup conn runNetwork =
        withPolicyWorker "policy-watch" (watchPolicies conn participants policies `finally` invalidate) $
          withPolicyWorker "policy-monitor" (monitor conn) runNetwork

  withAuthentication
    (contramap Authenticate tracer)
    signingKey
    otherParties
    (withEtcdNetworkSetup setup (contramap Etcd tracer) currentNetworkProtocolVersion conf)
    callback
    action
 where
  NetworkConfiguration{signingKey, otherParties} = conf

  -- Keep the network running across policy worker failures. Waiting in a
  -- separate thread lets shutdown cancel the supervisor even if RPC cleanup fails.
  withPolicyWorker name worker runNetwork =
    withAsyncLabelled (name <> "-supervisor", supervise) (const runNetwork)
   where
    supervise = forever $ do
      result <- withAsyncLabelled (name, worker) waitCatch
      let reason = either (toText . displayException) (const "stream ended") result
      traceWith tracer $ PolicyWorkerStopped (toText name) reason
      threadDelay 1

type PolicyDeclarations = Map Party (Signed PolicyAnnouncement)

policyKey :: Party -> ByteString
policyKey party = "policy/" <> encodeUtf8 (encodeBase16 $ serialize' party)

-- | Start from a consistent snapshot and watch from the next revision.
-- On reconnect or compaction, replace the snapshot before resuming.
watchPolicies :: Connection -> [Party] -> TVar IO (Maybe PolicyDeclarations) -> IO ()
watchPolicies conn parties policies = do
  snapshot <-
    nonStreaming conn (rpc @(Protobuf KV "range")) $
      defMessage & #key .~ "policy/" & #rangeEnd .~ "policy0"
  let revision = snapshot ^. #header . #revision
      !initial = foldl' updateEntry mempty (snapshot ^.. #kvs . traverse)
  atomically $ writeTVar policies $ Just initial
  biDiStreaming conn (rpc @(Protobuf Watch "watch")) $ \send recv -> do
    let request = defMessage & #key .~ "policy/" & #rangeEnd .~ "policy0" & #startRevision .~ (revision + 1)
    send . NextElem $ defMessage & #createRequest .~ request
    let loop current =
          recv >>= \case
            NoNextElem -> pure ()
            NextElem response
              | response ^. #canceled -> send NoNextElem
              | otherwise -> do
                  let !updated = foldl' updateEntry current (response ^.. #events . traverse . #kv)
                  atomically $ writeTVar policies $ Just updated
                  loop updated
    loop initial
 where
  partiesByKey = Map.fromList [(policyKey party, party) | party <- parties]
  -- A deletion or a malformed replacement invalidates the previous value.
  updateEntry current entry =
    case Map.lookup (entry ^. #key) partiesByKey of
      Nothing -> current
      Just expected ->
        case decodeFull' (entry ^. #value) of
          Right signed@Signed{party} | party == expected -> Map.insert party signed current
          _ -> Map.delete expected current

-- | Only signed replies to the current challenge count towards agreement.
policyStore :: Connection -> TVar IO (Maybe PolicyDeclarations) -> PolicyStore IO
policyStore conn policies =
  PolicyStore
    { publish = \declaration@Signed{party} ->
        retryPolicyStore $
          void $
            nonStreaming conn (rpc @(Protobuf KV "put")) $
              defMessage & #key .~ policyKey party & #value .~ serialize' declaration
    , load = atomically $ do
        current <- readTVar policies >>= maybe retry pure
        pure (Map.elems current, readTVar policies >>= check . (/= Just current))
    }
 where
  retryPolicyStore :: IO a -> IO a
  retryPolicyStore action = catchEtcdError action $ \_ -> threadDelay 1 >> retryPolicyStore action

-- | The latest hydra network protocol version. Used to identify
-- incompatibilities ahead of time.
--
-- Version 2: broadcast values carry a CBOR list of messages per etcd
-- revision (batched broadcast) instead of a single message.
currentNetworkProtocolVersion :: ProtocolVersion
currentNetworkProtocolVersion = ProtocolVersion 2

-- * Tracing

data NetworkLog
  = Authenticate AuthLog
  | Etcd EtcdLog
  | PolicyAgreement PolicyLog
  | PolicyWorkerStopped Text Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)
