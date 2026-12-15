{-# LANGUAGE DuplicateRecordFields #-}

module Hydra.TUI.Logging where

import Hydra.Prelude

import Hydra.API.ServerOutput (ApiMessage (..), Greetings (..), NetworkInfo (..), ServerOutput (..), TimedServerOutput (..))
import Hydra.Cardano.Api (Tx)
import Hydra.Client (HydraEvent (..))
import Hydra.TUI.Logging.Types (LogState (..), emptyLogState)
import Hydra.TUI.RenderMessage (renderMessage, toLogMessage)

-- | Skip replay noise before rendering or storing messages. Each update examines
-- only the incoming event and reports whether the visible log needs rebuilding.
updateLog :: Bool -> UTCTime -> HydraEvent Tx -> LogState -> (Bool, LogState)
updateLog live now event previous@LogState{replayedEvents} = case event of
  ClientConnected -> (True, emptyLogState)
  Update msg ->
    let counted = if live then previous else previous{replayedEvents = replayedEvents + 1}
     in case msg of
          ApiTimedServerOutput TimedServerOutput{output}
            | not live && ignoreDuringReplay output -> (False, counted)
          ApiGreetings Greetings{networkInfo = NetworkInfo{broadcastStall}} ->
            if isJust broadcastStall then add msg counted else (False, counted)
          _ -> add msg counted
  _ -> (False, previous)
 where
  add msg logs@LogState{logMessages} =
    (True, logs{logMessages = toLogMessage (renderMessage now msg) : logMessages})

-- | Historical status notifications do not describe the current node. Greetings
-- supplies the current status; all live outputs and unlisted events stay visible.
ignoreDuringReplay :: ServerOutput tx -> Bool
ignoreDuringReplay = \case
  NetworkConnected -> True
  NetworkDisconnected -> True
  NetworkVersionMismatch{} -> True
  NetworkBroadcastStalled{} -> True
  NetworkBroadcastResumed -> True
  NetworkClusterIDMismatch{} -> True
  PeerConnected{} -> True
  PeerDisconnected{} -> True
  NodeUnsynced{} -> True
  NodeSynced{} -> True
  _ -> False
