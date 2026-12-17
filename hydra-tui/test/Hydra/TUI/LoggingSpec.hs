{-# LANGUAGE DuplicateRecordFields #-}

module Hydra.TUI.LoggingSpec where

import Hydra.Prelude
import Test.Hydra.API.ServerOutput ()
import Test.Hydra.Chain.Direct.State ()
import Test.Hydra.Prelude

import Data.Time (UTCTime (..), fromGregorian)
import Hydra.API.ClientInput (ClientInput (Init))
import Hydra.API.ServerOutput (ApiMessage (..), ClientMessage (DepositRejectedByPolicy, InitRejectedByPolicy, RejectedInputBecauseUnsynced), Greetings (..), NetworkInfo (..), ServerOutput (..), TimedServerOutput (..))
import Hydra.Cardano.Api (Tx)
import Hydra.Client (HydraEvent (..))
import Hydra.Cluster.Fixture (aliceSk)
import Hydra.Network (Host (..), StallReason (..))
import Hydra.TUI.Logging (updateLog)
import Hydra.TUI.Logging.Types (LogMessage (..), LogState (..), Severity (..), emptyLogState)
import Hydra.TUI.Model qualified as Model
import Hydra.Tx (HeadId (..), deriveParty)
import Hydra.UserValidation (PolicyViolation (MaxUTxOCountExceeded))
import Test.QuickCheck (property)

spec :: Spec
spec = parallel $ do
  it "renders Init policy rejection as a live error" $ do
    let notification :: HydraEvent Tx
        notification = Update $ ApiClientMessage $ InitRejectedByPolicy Nothing [deriveParty aliceSk] []
        (changed, logs) = updateLog True now notification emptyLogState
    changed `shouldBe` True
    map message (logMessages logs) `shouldBe` ["Init rejected: policies have not agreed"]
    map severity (logMessages logs) `shouldBe` [Error]

  it "suppresses historical status notifications" $
    forM_ replayNoise $ \output -> do
      let (changed, logs) = updateLog False now (event output) emptyLogState
      changed `shouldBe` False
      logMessages logs `shouldBe` []

  it "retains every live server output" $
    property $ \(output :: ServerOutput Tx) ->
      let (changed, logs) = updateLog True now (event output) emptyLogState
       in changed && length (logMessages logs) == 1

  it "keeps a new network warning after replay completes" $ do
    let (_, logs) = updateLog True now (event mismatch) emptyLogState
    map message (Model.visibleLogMessages (connected headA) logs)
      `shouldBe` ["Network cluster ID mismatch"]

  it "retains history across Heads during replay" $ do
    let (_, openedA) = updateLog False now (event $ HeadIsOpen headA []) emptyLogState
        (_, readyA) = updateLog False now (event $ ReadyToFanout headA) openedA
        (_, openedB) = updateLog False now (event $ HeadIsOpen headB []) readyA
    map message (Model.visibleLogMessages (connected headA) readyA)
      `shouldBe` ["Ready to fan out", "Head is open"]
    map message (Model.visibleLogMessages (connected headB) openedB)
      `shouldBe` ["Head is open", "Ready to fan out", "Head is open"]

  it "does not display intermediate Head history before Greetings" $ do
    let (_, logs) = updateLog False now (event $ HeadIsOpen headA []) emptyLogState
        replaying = Model.Connected Model.emptyConnection{Model.headState = Model.Active $ Model.newActiveLink [] headA}
    Model.visibleLogMessages replaying logs `shouldBe` []
    length (Model.visibleLogMessages (connected headA) logs) `shouldBe` 1

  it "keeps completed history and warnings visible while disconnected" $ do
    let (_, opened) = updateLog True now (event $ HeadIsOpen headA []) emptyLogState
        (_, logs) = updateLog True now (event mismatch) opened
        (_, disconnected) = updateLog False now ClientDisconnected logs
    map message (Model.visibleLogMessages Model.Disconnected disconnected)
      `shouldBe` ["Network cluster ID mismatch", "Head is open"]
    Model.replayComplete Model.Disconnected `shouldBe` False

  it "rebuilds history on reconnect without duplicating Head events or old warnings" $ do
    let opened = event $ HeadIsOpen headA []
        (_, firstOpen) = updateLog True now opened emptyLogState
        (_, logs) = updateLog True now (event mismatch) firstOpen
        (_, reconnected) = updateLog False now ClientConnected logs
        (_, oldWarning) = updateLog False now (event mismatch) reconnected
        (_, replayed) = updateLog False now opened oldWarning
    Model.visibleLogMessages (Model.Connected Model.emptyConnection) replayed `shouldBe` []
    map message (Model.visibleLogMessages (connected headA) replayed) `shouldBe` ["Head is open"]
    map message (logMessages replayed) `shouldBe` ["Head is open"]

  it "shows the deposit policy rejection and keeps recovery visible" $ do
    let depositId = generateWith arbitrary 42
        notification = Update $ ApiClientMessage $ DepositRejectedByPolicy headA 1 depositId (MaxUTxOCountExceeded 2 1)
        (changed, logs) = updateLog True now notification emptyLogState
    changed `shouldBe` True
    map message (logMessages logs) `shouldBe` ["Deposit rejected by policy"]
    map severity (logMessages logs) `shouldBe` [Error]
    toString (foldMap detail $ logMessages logs) `shouldContain` "MaxUTxOCountExceeded"
    toString (foldMap detail $ logMessages logs) `shouldContain` "recovered after its deadline"

  it "keeps command errors visible before a Head opens" $ do
    let (_, logs) = updateLog True now (Update $ ApiClientMessage $ RejectedInputBecauseUnsynced Init 5) emptyLogState
        idle = Model.Connected Model.emptyConnection{Model.me = Model.Identified $ deriveParty aliceSk}
    length (Model.visibleLogMessages idle logs) `shouldBe` 1

  it "keeps a live ignored initialization visible while Idle" $ do
    let (_, logs) = updateLog True now (event $ IgnoredHeadInitializing headA 10 [] []) emptyLogState
        idle = Model.Connected Model.emptyConnection{Model.me = Model.Identified $ deriveParty aliceSk}
    map message (Model.visibleLogMessages idle logs)
      `shouldBe` ["Ignored head initializing"]

  it "keeps an ongoing broadcast warning when another Head opens" $ do
    let (_, openedA) = updateLog True now (event $ HeadIsOpen headA []) emptyLogState
        (_, stalled) = updateLog True now (event $ NetworkBroadcastStalled 10 NoProgress) openedA
        (_, openedB) = updateLog True now (event $ HeadIsOpen headB []) stalled
    map message (Model.visibleLogMessages (connected headB) openedB)
      `shouldBe` ["Head is open", "Outbound message queue is not draining", "Head is open"]

  it "keeps recovery results for an earlier Head" $ do
    let (_, logs) = updateLog True now (event $ HeadIsOpen headB []) emptyLogState
        recovery = event $ CommitRecovered headA mempty (generateWith arbitrary 42)
        (changed, updated) = updateLog True now recovery logs
    changed `shouldBe` True
    length (Model.visibleLogMessages (connected headB) updated) `shouldBe` 2

  it "counts a large replay without retaining unrelated messages" $ do
    let events = replicate 100_000 (event mismatch)
        logs = foldl' (\s e -> snd $ updateLog False now e s) emptyLogState events
        replaying = Model.Connected Model.emptyConnection
    logMessages logs `shouldBe` []
    Model.replayProgress replaying logs
      `shouldBe` Just "Replaying history… 100000 events processed"
    Model.replayProgress (connected headA) logs `shouldBe` Nothing

  it "does not traverse accumulated history when discarding an event" $ do
    let logs = emptyLogState{logMessages = error "history must not be traversed"}
        (changed, updated) = updateLog False now (event mismatch) logs
    changed `shouldBe` False
    replayedEvents updated `shouldBe` 1

  it "reports only the current stall from Greetings, not historical stalls" $
    forM_ [Nothing, Just NoProgress, Just BacklogFull] $ \stall -> do
      let (_, replayed) = updateLog False now (event $ NetworkBroadcastStalled 10 NoProgress) emptyLogState
          greeting = (generateWith arbitrary 42){networkInfo = NetworkInfo True stall mempty}
          (_, logs) = updateLog True now (Update $ ApiGreetings greeting) replayed
      logMessages replayed `shouldBe` []
      map severity (logMessages logs) `shouldBe` maybe [] (const [Error]) stall

  it "retains Head history when replay contains mostly network noise" $ do
    let batch = [event $ ReadyToFanout headA, event mismatch, event $ PeerDisconnected $ Host "localhost" 5001]
        logs = foldl' (\s e -> snd $ updateLog False now e s) emptyLogState (concat $ replicate 1_000 batch)
    replayedEvents logs `shouldBe` 3_000
    length (Model.visibleLogMessages (connected headA) logs) `shouldBe` 1_000

now :: UTCTime
now = UTCTime (fromGregorian 2026 1 1) 0

headA, headB :: HeadId
headA = UnsafeHeadId "head-a"
headB = UnsafeHeadId "head-b"

mismatch :: ServerOutput Tx
mismatch = NetworkClusterIDMismatch "expected peers" "other peers"

replayNoise :: [ServerOutput Tx]
replayNoise =
  [ NetworkConnected
  , NetworkDisconnected
  , NetworkVersionMismatch (generateWith arbitrary 42) Nothing
  , NetworkBroadcastStalled 10 NoProgress
  , NetworkBroadcastResumed
  , mismatch
  , PeerConnected $ Host "localhost" 5001
  , PeerDisconnected $ Host "localhost" 5001
  , NodeUnsynced 0 now 5
  , NodeSynced 0 now 0
  ]

event :: ServerOutput Tx -> HydraEvent Tx
event output = Update $ ApiTimedServerOutput TimedServerOutput{output, time = now, seq = 0}

connected :: HeadId -> Model.ConnectedState
connected headId =
  Model.Connected
    Model.emptyConnection
      { Model.me = Model.Identified $ deriveParty aliceSk
      , Model.headState = Model.Active $ Model.newActiveLink [] headId
      }
