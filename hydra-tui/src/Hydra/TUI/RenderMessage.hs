{-# LANGUAGE DuplicateRecordFields #-}

module Hydra.TUI.RenderMessage (
  RenderedMessage (..),
  renderMessage,
  toLogMessage,
) where

import Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Hydra.API.ClientInput (ClientInput (..))
import Hydra.API.ServerOutput (
  ApiMessage (..),
  ClientMessage (..),
  DecommitInvalidReason (..),
  Greetings (..),
  InvalidInput (..),
  NetworkInfo (..),
  ServerOutput (..),
  TimedServerOutput (..),
 )
import Hydra.Cardano.Api hiding (Active, txId)
import Hydra.Chain (PostTxError (..), failureReason, reason, redeemerPtr)
import Hydra.Chain.Direct.State ()
import Hydra.Network (StallReason (..))
import Hydra.TUI.Drawing.Utils (prettyHeadId, prettyTxId)
import Hydra.TUI.Logging.Types (LogMessage (..), Severity (..))
import Hydra.Tx (HeadId, Snapshot (..), SnapshotNumber, txId)

-- | A fully-rendered API message, ready to be turned into a 'LogMessage'.
-- The three representations are kept separate so the TUI can show a short
-- summary in lists, a structured detail view, and the raw JSON when the user
-- toggles the detail pane.
data RenderedMessage = RenderedMessage
  { rmSeverity :: Severity
  , rmTime :: UTCTime
  , rmSummary :: Text
  , rmDetail :: Text
  , rmRawJson :: Text
  }

-- | Convert a 'RenderedMessage' to a 'LogMessage'.
toLogMessage :: RenderedMessage -> LogMessage
toLogMessage RenderedMessage{rmSeverity, rmTime, rmSummary, rmDetail, rmRawJson} =
  LogMessage
    { severity = rmSeverity
    , message = rmSummary
    , detail = rmDetail
    , time = rmTime
    , rawJson = rmRawJson
    }

-- | Render any API message into its three representations: summary, detail, raw JSON.
renderMessage :: UTCTime -> ApiMessage Tx -> RenderedMessage
renderMessage now = \case
  ApiTimedServerOutput tso@TimedServerOutput{time, output} ->
    renderServerOutput time output (encodeJson tso)
  ApiClientMessage msg ->
    renderClientMessage now msg (encodeJson msg)
  ApiGreetings g ->
    renderGreetings now g (encodeJson g)
  ApiInvalidInput ii ->
    renderInvalidInput now ii (encodeJson ii)

-- ---------------------------------------------------------------------------
-- Internal helpers
-- ---------------------------------------------------------------------------

encodeJson :: ToJSON a => a -> Text
encodeJson = TL.toStrict . TLE.decodeUtf8 . encodePretty . toJSON

mk :: Severity -> UTCTime -> Text -> [Text] -> Text -> RenderedMessage
mk sev t summary detailLines raw =
  RenderedMessage
    { rmSeverity = sev
    , rmTime = t
    , rmSummary = summary
    , rmDetail = T.intercalate "\n" detailLines
    , rmRawJson = raw
    }

fld :: Text -> Text -> Text
fld lbl val = lbl <> ": " <> val

-- ---------------------------------------------------------------------------
-- ServerOutput (29 constructors)
-- ---------------------------------------------------------------------------

renderServerOutput :: UTCTime -> ServerOutput Tx -> Text -> RenderedMessage
renderServerOutput time output raw = case output of
  NetworkConnected ->
    mk Success time "Network connected" ["Network connected successfully."] raw
  NetworkDisconnected ->
    mk Error time "Network disconnected" ["Lost connection to the network."] raw
  NetworkVersionMismatch{ourVersion, theirVersion} ->
    mk
      Error
      time
      "Network version mismatch"
      [ fld "Our version" (show ourVersion)
      , fld "Their version" (maybe "(unknown)" show theirVersion)
      , "Check that all nodes run compatible versions."
      ]
      raw
  NetworkClusterIDMismatch{clusterPeers, misconfiguredPeers} ->
    mk
      Error
      time
      "Network cluster ID mismatch"
      [ fld "Cluster peers" clusterPeers
      , fld "Misconfigured peers" misconfiguredPeers
      ]
      raw
  NetworkBroadcastStalled{pendingBroadcasts, stallReason} ->
    mk
      Error
      time
      ( case stallReason of
          NoProgress -> "Outbound message queue is not draining"
          BacklogFull -> "Outbound message queue is backed up faster than it can send"
      )
      [ fld "Pending broadcasts" (show pendingBroadcasts)
      , "Messages are queued in memory and go out once it drains, but stopping the node now discards them. New transactions are refused meanwhile."
      ]
      raw
  NetworkBroadcastResumed ->
    mk Success time "Outbound message queue is draining again" ["Queued messages are being sent."] raw
  PeerConnected{peer} ->
    mk Info time ("Peer connected: " <> show peer) [fld "Peer" (show peer)] raw
  PeerDisconnected{peer} ->
    mk Error time ("Peer disconnected: " <> show peer) [fld "Peer" (show peer)] raw
  HeadIsOpen{headId, parties} ->
    mk
      Success
      time
      "Head is open"
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Parties" (show (length parties))
      ]
      raw
  HeadIsClosed{headId, snapshotNumber, contestationDeadline} ->
    mk
      Info
      time
      ("Head closed at snapshot " <> show snapshotNumber)
      (closedDetails headId snapshotNumber contestationDeadline <> ["Submit a contest transaction before the deadline to challenge."])
      raw
  HeadIsContested{headId, snapshotNumber, contestationDeadline} ->
    mk
      Info
      time
      ("Head contested at snapshot " <> show snapshotNumber)
      (closedDetails headId snapshotNumber contestationDeadline)
      raw
  ReadyToFanout{headId} ->
    mk
      Success
      time
      "Ready to fan out"
      [ fld "Head ID" (prettyHeadId headId)
      , "Contestation period has passed. You can now submit a fanout transaction."
      ]
      raw
  HeadPartiallyFannedOut{headId, distributedUTxO, remainingUTxO} ->
    mk
      Success
      time
      "Head partially fanned out"
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Distributed outputs" (show (UTxO.size distributedUTxO))
      , fld "Remaining outputs" (show (UTxO.size remainingUTxO))
      ]
      raw
  HeadIsFinalized{headId, finalizedUTxO} ->
    mk
      Success
      time
      "Head finalized"
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Distributed outputs" (show (UTxO.size finalizedUTxO))
      ]
      raw
  TxValid{headId, transactionId} ->
    mk
      Success
      time
      ("Transaction " <> prettyTxId transactionId <> " valid")
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Transaction ID" (prettyTxId transactionId)
      , "Transaction accepted and will be included in the next snapshot."
      ]
      raw
  TxInvalid{headId, transaction, validationError} ->
    mk
      Error
      time
      ("Transaction " <> prettyTxId (txId transaction) <> " invalid")
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Transaction ID" (prettyTxId (txId transaction))
      , fld "Validation error" (show validationError)
      ]
      raw
  SnapshotConfirmed{headId, snapshot = Snapshot{number, version, confirmed}} ->
    let txCount = length confirmed
        countLabel
          | txCount == 0 = " (empty)"
          | txCount == 1 = " (1 transaction)"
          | otherwise = " (" <> show txCount <> " transactions)"
     in mk
          Info
          time
          ("Snapshot #" <> show number <> "." <> show version <> " confirmed" <> countLabel)
          ( [ fld "Head ID" (prettyHeadId headId)
            , fld "Snapshot number" (show number)
            , fld "Version" (show version)
            , fld "Transactions" (if txCount == 0 then "none" else show txCount)
            ]
              <> ((\tx -> "  " <> prettyTxId (txId tx)) <$> confirmed)
          )
          raw
  IgnoredHeadInitializing{headId, contestationPeriod, parties, participants} ->
    mk
      Info
      time
      "Ignored head initializing"
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Contestation period" (show contestationPeriod)
      , fld "Parties" (show (length parties))
      , fld "Participants" (show (length participants))
      , "This node did not participate in the head initialization."
      ]
      raw
  DecommitRequested{headId, decommitTx, utxoToDecommit} ->
    mk
      Info
      time
      ("Decommit requested: " <> prettyTxId (txId decommitTx))
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Decommit tx" (prettyTxId (txId decommitTx))
      , utxoBlock "UTxO to decommit" utxoToDecommit
      ]
      raw
  DecommitInvalid{headId, decommitTx, decommitInvalidReason} ->
    mk
      Error
      time
      ("Decommit invalid: " <> prettyTxId (txId decommitTx))
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Decommit tx" (prettyTxId (txId decommitTx))
      , fld "Reason" (renderDecommitInvalidReason decommitInvalidReason)
      ]
      raw
  DecommitApproved{headId, decommitTxId, utxoToDecommit} ->
    mk
      Success
      time
      ("Decommit approved: " <> prettyTxId decommitTxId)
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Decommit tx" (prettyTxId decommitTxId)
      , utxoBlock "UTxO to decommit" utxoToDecommit
      ]
      raw
  DecommitFinalized{headId, distributedUTxO} ->
    mk
      Success
      time
      "Decommit finalized"
      [ fld "Head ID" (prettyHeadId headId)
      , utxoBlock "Distributed UTxO" distributedUTxO
      ]
      raw
  CommitRecorded{headId, utxoToCommit, pendingDeposit, deadline} ->
    mk
      Success
      time
      ("Deposit recorded: " <> prettyTxId pendingDeposit)
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Deposit tx ID" (prettyTxId pendingDeposit)
      , fld "Deadline" (show deadline)
      , utxoBlock "UTxO to commit" utxoToCommit
      , "Waiting for approval before funds enter the head."
      ]
      raw
  DepositActivated{headId, depositTxId, deadline, chainTime} ->
    mk
      Info
      time
      ("Deposit activated: " <> prettyTxId depositTxId)
      (depositDetails headId depositTxId deadline chainTime)
      raw
  DepositExpired{headId, depositTxId, deadline, chainTime} ->
    mk
      Error
      time
      ("Deposit expired: " <> prettyTxId depositTxId)
      (depositDetails headId depositTxId deadline chainTime <> ["The deposit was not approved in time and has expired."])
      raw
  CommitApproved{headId, utxoToCommit} ->
    mk
      Success
      time
      "Commit approved"
      [ fld "Head ID" (prettyHeadId headId)
      , utxoBlock "UTxO committed" utxoToCommit
      ]
      raw
  CommitFinalized{headId, depositTxId} ->
    mk
      Success
      time
      ("Commit finalized: " <> prettyTxId depositTxId)
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Deposit tx ID" (prettyTxId depositTxId)
      , "Funds are now in the head."
      ]
      raw
  CommitRecovered{headId, recoveredUTxO, recoveredTxId} ->
    mk
      Info
      time
      ("Commit recovered: " <> prettyTxId recoveredTxId)
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Recovered tx ID" (prettyTxId recoveredTxId)
      , utxoBlock "Recovered UTxO" recoveredUTxO
      , "The pending deposit was recovered back to L1."
      ]
      raw
  SnapshotSideLoaded{headId, snapshotNumber} ->
    mk
      Info
      time
      ("Snapshot #" <> show snapshotNumber <> " side-loaded")
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Snapshot number" (show snapshotNumber)
      , "Local state reset; pending transactions pruned."
      ]
      raw
  EventLogRotated{} ->
    mk Info time "Checkpoint triggered" ["Head state event log checkpoint triggered."] raw
  NodeUnsynced{chainSlot, chainTime, drift} ->
    mk
      Error
      time
      "Node out of sync"
      [ fld "Chain slot" (show chainSlot)
      , fld "Chain time" (show chainTime)
      , fld "Drift" (show drift)
      , "Node state is behind the chain backend. Transactions will be rejected."
      ]
      raw
  NodeSynced{chainSlot, chainTime, drift} ->
    mk
      Info
      time
      "Node back in sync"
      [ fld "Chain slot" (show chainSlot)
      , fld "Chain time" (show chainTime)
      , fld "Drift" (show drift)
      ]
      raw

-- ---------------------------------------------------------------------------
-- Client messages
-- ---------------------------------------------------------------------------

renderClientMessage :: UTCTime -> ClientMessage Tx -> Text -> RenderedMessage
renderClientMessage now msg raw = case msg of
  CommandFailed{clientInput} ->
    mk
      Error
      now
      ("Invalid command: " <> show clientInput)
      [ fld "Command" (show clientInput)
      , case clientInput of
          Fanout ->
            "A partial fanout is already in progress for this head — use Partial fanout [P] to continue draining it."
          PartialFanout{} ->
            "Invalid selection: the head is not ready to fan out, or the chosen UTxO is not part of what remains."
          _ -> "This command is not valid in the current head state."
      ]
      raw
  PostTxOnChainFailed{postTxError} ->
    let summary = case postTxError of
          NotEnoughFuel _ ->
            "Not enough Fuel. Please provide more to the internal wallet and try again."
          _ -> "On-chain transaction failed"
     in mk Error now summary (renderPostTxError postTxError) raw
  RejectedInputBecauseBroadcastStalled{clientInput, pendingBroadcasts, stallReason} ->
    mk
      Error
      now
      ( "Command rejected: outbound message queue "
          <> case stallReason of
            NoProgress -> "is not draining"
            BacklogFull -> "is backed up faster than it can send"
      )
      [ fld "Command" (show clientInput)
      , fld "Pending broadcasts" (show pendingBroadcasts)
      , "Retry once the queue is draining again."
      ]
      raw
  RejectedInputBecauseUnsynced{clientInput, drift} ->
    mk
      Error
      now
      "Command rejected: node not synced"
      [ fld "Command" (show clientInput)
      , fld "Sync drift" (show drift)
      , "Wait for the node to catch up with the chain before retrying."
      ]
      raw
  InitRejectedByPolicy{ourPolicy, missingParties, mismatchedPolicies} ->
    mk
      Error
      now
      "Init rejected: policies have not agreed"
      [ fld "Our policy" (maybe "No policy" show ourPolicy)
      , fld "Missing participants" (show missingParties)
      , fld "Different policies" (show mismatchedPolicies)
      , "Correct the policies, restart the affected nodes, and send Init again."
      ]
      raw
  SnapshotRequestRejectedByPolicy{headId, snapshotNumber, transactionId, depositTxId, policyViolation} ->
    mk
      Error
      now
      "Snapshot request rejected by policy"
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Snapshot" (show snapshotNumber)
      , fld "Transaction ID" (maybe "None" prettyTxId transactionId)
      , fld "Deposit transaction ID" (maybe "None" prettyTxId depositTxId)
      , fld "Policy violation" (show policyViolation)
      ]
      raw
  DepositRejectedByPolicy{headId, snapshotNumber, rejectedDepositTxId, policyViolation} ->
    mk
      Error
      now
      "Deposit rejected by policy"
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Snapshot" (show snapshotNumber)
      , fld "Deposit transaction ID" (prettyTxId rejectedDepositTxId)
      , fld "Policy violation" (show policyViolation)
      , "The deposit remains pending and can be recovered after its deadline."
      ]
      raw
  TxPrunedByPolicy{headId, snapshotNumber, prunedTransactionId, policyViolation} ->
    mk
      Error
      now
      "Transaction pruned by policy"
      [ fld "Head ID" (prettyHeadId headId)
      , fld "Snapshot" (show snapshotNumber)
      , fld "Transaction ID" (prettyTxId prunedTransactionId)
      , fld "Policy violation" (show policyViolation)
      , "Removed from local proposals after rebasing; other transactions can continue."
      ]
      raw
  RejectRecoverBeforeDeadline{recoverTxId, depositDeadline} ->
    mk
      Error
      now
      "Recovery rejected: deposit deadline has not passed"
      [ fld "Deposit transaction ID" (prettyTxId recoverTxId)
      , fld "Deposit deadline" (show depositDeadline)
      ]
      raw
  SideLoadSnapshotRejected{clientInput, requirementFailure} ->
    mk
      Error
      now
      "Side-load snapshot rejected"
      [ fld "Command" (show clientInput)
      , fld "Failure" (show requirementFailure)
      ]
      raw

-- ---------------------------------------------------------------------------
-- Greetings
-- ---------------------------------------------------------------------------

renderGreetings :: UTCTime -> Greetings Tx -> Text -> RenderedMessage
renderGreetings now Greetings{me, headStatus, hydraHeadId, hydraNodeVersion, chainSyncedStatus, networkInfo = NetworkInfo{broadcastStall}} =
  mk
    (maybe Info (const Error) broadcastStall)
    now
    summary
    ( [ fld "Node version" (toText hydraNodeVersion)
      , fld "Party" (show me)
      , fld "Head status" (show headStatus)
      , fld "Chain sync" (show chainSyncedStatus)
      ]
        <> maybe [] (\hid -> [fld "Head ID" (prettyHeadId hid)]) hydraHeadId
        <> maybe [] (const [summary]) broadcastStall
    )
 where
  summary = case broadcastStall of
    Nothing -> "Connected to hydra-node " <> toText hydraNodeVersion
    Just NoProgress -> "Outbound message queue is not draining"
    Just BacklogFull -> "Outbound message queue is backed up faster than it can send"

-- ---------------------------------------------------------------------------
-- InvalidInput
-- ---------------------------------------------------------------------------

renderInvalidInput :: UTCTime -> InvalidInput -> Text -> RenderedMessage
renderInvalidInput now InvalidInput{reason, input} =
  mk
    Error
    now
    "Invalid input"
    [ fld "Reason" (toText reason)
    , fld "Input" input
    ]

-- ---------------------------------------------------------------------------
-- Utilities
-- ---------------------------------------------------------------------------

-- | Render a UTxO map as a labelled block: "Label:\n  txin ↦ ₳ X.XXXXXX\n  ...".
-- Embeds newlines so it can be used as a single item in a detail-lines list.
utxoBlock :: Text -> UTxO -> Text
utxoBlock lbl u
  | null entries = lbl <> ": (none)"
  | otherwise = T.intercalate "\n" $ (lbl <> ":") : (("  " <>) . renderUTxOEntry <$> entries)
 where
  entries = UTxO.toList u

-- | Render a UTxO entry as "txin ↦ ₳ X.XXXXXX" (full txin, ADA-denominated).
renderUTxOEntry :: (TxIn, TxOut CtxUTxO) -> Text
renderUTxOEntry (txin, TxOut _ val _ _) =
  let Coin l = selectLovelace val
      (ada, frac) = abs l `divMod` 1_000_000
      fracStr = show frac
      padded = T.replicate (6 - length fracStr) "0" <> T.pack fracStr
      sign = if l < 0 then "-" else ""
   in renderTxIn txin <> " ↦ ₳ " <> sign <> T.pack (show ada) <> "." <> padded

renderDecommitInvalidReason :: DecommitInvalidReason Tx -> Text
renderDecommitInvalidReason = \case
  DecommitTxInvalid{validationError} -> "Transaction invalid: " <> show validationError
  DecommitAlreadyInFlight{otherDecommitTxId} -> "Another decommit already in flight: " <> show otherDecommitTxId
  DepositInFlight{depositTxId} -> "A deposit is in flight, recover or await it first: " <> show depositTxId

renderPostTxError :: PostTxError Tx -> [Text]
renderPostTxError = \case
  NotEnoughFuel _ ->
    [ "Not enough fuel."
    , "Add ADA to the internal wallet and try again."
    ]
  InternalWalletError{reason} ->
    [ fld "Internal wallet error" reason
    ]
  ScriptFailedInWallet{redeemerPtr, failureReason} ->
    [ "Script execution failed in wallet."
    , fld "Redeemer" redeemerPtr
    , fld "Reason" failureReason
    ]
  FailedToPostTx{failureReason} ->
    [ "Failed to submit transaction to the chain."
    , fld "Reason" failureReason
    ]
  FailedToConstructDepositTx{failureReason} -> failedToConstruct "deposit" (Just failureReason)
  FailedToConstructRecoverTx{failureReason} -> failedToConstruct "recover" (Just failureReason)
  FailedToConstructIncrementTx{failureReason} -> failedToConstruct "increment" (Just failureReason)
  FailedToConstructDecrementTx{failureReason} -> failedToConstruct "decrement" (Just failureReason)
  FailedToConstructCloseTx{failureReason} -> failedToConstruct "close" (Just failureReason)
  FailedToConstructContestTx{failureReason} -> failedToConstruct "contest" (Just failureReason)
  FailedToConstructFanoutTx -> failedToConstruct "fanout" Nothing
  err ->
    [ fld "On-chain error" (show err)
    ]

failedToConstruct :: Text -> Maybe Text -> [Text]
failedToConstruct name reason =
  ("Failed to construct " <> name <> " transaction.") : maybe [] (\r -> [fld "Reason" r]) reason

closedDetails :: HeadId -> SnapshotNumber -> UTCTime -> [Text]
closedDetails headId snapshotNumber contestationDeadline =
  [ fld "Head ID" (prettyHeadId headId)
  , fld "Snapshot" (show snapshotNumber)
  , fld "Contestation deadline" (show contestationDeadline)
  ]

depositDetails :: HeadId -> TxId -> UTCTime -> UTCTime -> [Text]
depositDetails headId depositTxId deadline chainTime =
  [ fld "Head ID" (prettyHeadId headId)
  , fld "Deposit tx ID" (prettyTxId depositTxId)
  , fld "Deadline" (show deadline)
  , fld "Chain time" (show chainTime)
  ]
