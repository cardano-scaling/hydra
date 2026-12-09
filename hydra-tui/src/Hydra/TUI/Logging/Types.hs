module Hydra.TUI.Logging.Types where

import Hydra.Prelude

type Severity :: Type
data Severity
  = Success
  | Info
  | Error
  deriving stock (Eq, Show, Generic)

type LogMessage :: Type
data LogMessage = LogMessage
  { severity :: Severity
  , message :: Text
  , detail :: Text
  , time :: UTCTime
  , rawJson :: Text
  }
  deriving stock (Eq, Show, Generic)

type EventHistoryFilter :: Type
data EventHistoryFilter = ShowAll | ErrorsOnly
  deriving stock (Eq, Show, Generic)

type LogState :: Type
data LogState = LogState
  { logMessages :: [LogMessage]
  , replayedEvents :: !Natural
  }
  deriving stock (Eq, Show, Generic)

emptyLogState :: LogState
emptyLogState = LogState{logMessages = [], replayedEvents = 0}
