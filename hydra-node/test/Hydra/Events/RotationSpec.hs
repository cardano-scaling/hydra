module Hydra.Events.RotationSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Control.Monad (foldM)
import Control.Tracer.JSON (showLogsOnFailure)
import Data.EventSource (EventId, EventSink (..), HasEventId (..), getEvents)
import Data.EventSource.Rotation (EventStore (..), RotationConfig (..), newRotatedEventStore)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Hydra.Cardano.Api (verificationKeyHash)
import Hydra.Chain (OnChainTx (..))
import Hydra.Chain.ChainState (IsChainState)
import Hydra.HeadLogic (HeadState (..), StateChanged (..), aggregateNodeState)
import Hydra.HeadLogic.Deposit qualified as Deposit
import Hydra.HeadLogic.StateEvent (StateEvent (..), mkCheckpoint)
import Hydra.Ledger.Simple (SimpleTx, simpleLedger)
import Hydra.Node (DraftHydraNode, hydrate)
import Hydra.Node.State (NodeState (..), initNodeState, pendingDeposits)
import Hydra.NodeSpec (createMockEventStore, inputsToOpenHead, notConnect, observationInput, primeWith, primeWithTime, runToCompletion)
import Hydra.Tx.ContestationPeriod (toNominalDiffTime)
import Test.Hydra.Ledger.Simple (utxoRef)
import Test.Hydra.Node.Fixture (testEnvironment, testHeadId)
import Test.Hydra.Tx.Fixture (cperiod)
import Test.Hydra.Tx.Gen (genVerificationKey)
import Test.QuickCheck (Positive (..), choose, sized)
import Test.QuickCheck.Instances.Natural ()

spec :: Spec
spec = parallel $ do
  describe "Log rotation" $ do
    -- Set up a hydrate function with fixtures curried
    let setupHydrate ::
          ( ( EventStore (StateEvent SimpleTx) IO ->
              [EventSink (StateEvent SimpleTx) IO] ->
              IO (DraftHydraNode SimpleTx IO)
            ) ->
            IO ()
          ) ->
          IO ()
        setupHydrate action =
          showLogsOnFailure "RotationSpec" $ \tracer -> do
            let testHydrate = hydrate tracer testEnvironment simpleLedger 0
            action testHydrate
    around setupHydrate $ do
      it "rotates while running" $ \testHydrate -> do
        failAfter 10 $ do
          eventStore <- createMockEventStore
          -- NOTE: because there will be 5 inputs processed in total, after ticks,
          -- this is hardcoded to ensure we get a checkpoint + single event at the end
          let rotationConfig = RotateAfter 2
          let s0 = initNodeState 0
          rotatingEventStore <- newRotatedEventStore rotationConfig s0 mkAggregator mkCheckpoint eventStore
          testHydrate rotatingEventStore []
            >>= notConnect
            >>= primeWithTime
            >>= primeWith inputsToOpenHead
            >>= runToCompletion
          rotatedHistory <- getEvents (eventSource rotatingEventStore)
          length rotatedHistory `shouldBe` 1
      it "consistent state after restarting with rotation" $ \testHydrate -> do
        failAfter 10 $ do
          eventStore <- createMockEventStore
          -- NOTE: because there will be 6 inputs processed in total, after ticks,
          -- this is hardcoded to ensure we get a single checkpoint event at the end
          let rotationConfig = RotateAfter 1
          let s0 = initNodeState 0
          rotatingEventStore <- newRotatedEventStore rotationConfig s0 mkAggregator mkCheckpoint eventStore
          testHydrate rotatingEventStore []
            >>= notConnect
            >>= primeWithTime
            >>= primeWith inputsToOpenHead
            >>= runToCompletion
          now <- getCurrentTime
          let contestationDeadline = toNominalDiffTime cperiod `addUTCTime` now
          let closeInput = observationInput $ OnCloseTx testHeadId 0 contestationDeadline mempty
          testHydrate rotatingEventStore []
            >>= notConnect
            >>= primeWith [closeInput]
            >>= runToCompletion
          [checkpoint] <- getEvents (eventSource rotatingEventStore)
          case stateChanged checkpoint of
            Checkpoint{state = NodeInSync{headState = Closed{}}} -> pure ()
            _ -> fail ("unexpected: " <> show checkpoint)
      it "preserves pending deposits after restarting with rotation" $ \testHydrate -> do
        failAfter 10 $ do
          eventStore <- createMockEventStore
          -- Rotate aggressively so the stored history ends with a single
          -- checkpoint capturing the recorded deposit.
          let rotationConfig = RotateAfter 1
          let s0 = initNodeState 0
          rotatingEventStore <- newRotatedEventStore rotationConfig s0 mkAggregator mkCheckpoint eventStore
          now <- getCurrentTime
          let deadline = toNominalDiffTime cperiod `addUTCTime` now
          let depositTxId = 1
          let signer = verificationKeyHash (generateWith genVerificationKey 1)
          let depositInput = observationInput $ OnDepositTx testHeadId depositTxId (utxoRef 1) now deadline (fromList [signer])
          testHydrate rotatingEventStore []
            >>= notConnect
            >>= primeWithTime
            >>= primeWith (inputsToOpenHead <> [depositInput])
            >>= runToCompletion
          -- Restart reconstructs the node state exactly like 'hydrate' does:
          -- fold the stored events (a single checkpoint) with 'aggregateNodeState'.
          events <- getEvents (eventSource rotatingEventStore)
          let restored = foldl' mkAggregator s0 events
          Map.map Deposit.depositSigners (pendingDeposits restored) `shouldBe` Map.singleton depositTxId (fromList [signer])
      it "a rotated and non-rotated node have consistent state" $ \testHydrate -> do
        -- prepare inputs
        now <- getCurrentTime
        let contestationDeadline = toNominalDiffTime cperiod `addUTCTime` now
        let closeInput = observationInput $ OnCloseTx testHeadId 0 contestationDeadline mempty
        let inputs = inputsToOpenHead ++ [closeInput]
        failAfter 10 $ do
          eventStore <- createMockEventStore
          -- NOTE: because there will be 6 inputs processed in total, after ticks,
          -- this is hardcoded to ensure we get a single checkpoint event at the end
          let rotationConfig = RotateAfter 1
          -- run rotated event store with prepared inputs
          let s0 = initNodeState 0
          rotatingEventStore <- newRotatedEventStore rotationConfig s0 mkAggregator mkCheckpoint eventStore
          testHydrate rotatingEventStore []
            >>= notConnect
            >>= primeWith inputs
            >>= runToCompletion
          -- run non-rotated event store with prepared inputs
          eventStore' <- createMockEventStore
          testHydrate eventStore' []
            >>= notConnect
            >>= primeWith inputs
            >>= runToCompletion
          -- aggregating stored events should yield consistent states
          [StateEvent{stateChanged = checkpoint}] <- getEvents (eventSource rotatingEventStore)
          events' <- getEvents (eventSource eventStore')
          let checkpoint' = foldl' mkAggregator s0 events'
          checkpoint `shouldBe` Checkpoint checkpoint'
      it "a restarted and non-restarted node have consistent rotation" $ \testHydrate -> do
        -- prepare inputs
        now <- getCurrentTime
        let contestationDeadline = toNominalDiffTime cperiod `addUTCTime` now
        let closeInput = observationInput $ OnCloseTx testHeadId 0 contestationDeadline mempty
        let inputs = inputsToOpenHead ++ [closeInput]
        let inputs1 = take 3 inputs
        let inputs2 = drop 3 inputs
        failAfter 10 $ do
          let s0 = initNodeState 0
          -- NOTE: because there will be 6 inputs processed in total, after ticks,
          -- this is hardcoded to ensure we get a single checkpoint event at the end
          let rotationConfig = RotateAfter 1
          -- run restarted node with prepared inputs
          eventStore <- createMockEventStore
          rotatingEventStore1 <- newRotatedEventStore rotationConfig s0 mkAggregator mkCheckpoint eventStore
          testHydrate rotatingEventStore1 []
            >>= notConnect
            >>= primeWithTime
            >>= primeWith inputs1
            >>= runToCompletion
          rotatingEventStore2 <- newRotatedEventStore rotationConfig s0 mkAggregator mkCheckpoint rotatingEventStore1
          testHydrate rotatingEventStore2 []
            >>= notConnect
            >>= primeWith inputs2
            >>= runToCompletion
          -- run non-restarted node with prepared inputs
          eventStore' <- createMockEventStore
          rotatingEventStore' <- newRotatedEventStore rotationConfig s0 mkAggregator mkCheckpoint eventStore'
          testHydrate rotatingEventStore' []
            >>= notConnect
            >>= primeWithTime
            >>= primeWith inputs
            >>= runToCompletion
          -- stored events should yield consistent checkpoint events
          [StateEvent{eventId = eventId, stateChanged = checkpoint}] <- getEvents (eventSource rotatingEventStore2)
          [StateEvent{eventId = eventId', stateChanged = checkpoint'}] <- getEvents (eventSource rotatingEventStore')
          checkpoint `shouldBe` checkpoint'
          -- stored events should yield consistent event id
          eventId `shouldBe` eventId'

  describe "Rotation algorithm" $ do
    prop "rotates on startup" $
      \(Positive x, Positive delta) -> do
        eventStore@EventStore{eventSource, eventSink} <- createMockEventStore
        let y = x + delta
        let totalEvents = toInteger y
        let events = TrivialEvent <$> [1 .. fromInteger totalEvents]
        mapM_ (putEvent eventSink) events
        unrotatedHistory <- getEvents eventSource
        toInteger (length unrotatedHistory) `shouldBe` totalEvents
        let rotationConfig = RotateAfter x
        let s0 :: [TrivialEvent]
            s0 = []
        let aggregator :: [TrivialEvent] -> TrivialEvent -> [TrivialEvent]
            aggregator s e = e : s
        let checkpointer :: [TrivialEvent] -> EventId -> UTCTime -> TrivialEvent
            checkpointer s _ _ = trivialCheckpoint s
        EventStore{eventSource = rotatedEventSource} <- newRotatedEventStore rotationConfig s0 aggregator checkpointer eventStore
        rotatedHistory <- getEvents rotatedEventSource
        length rotatedHistory `shouldBe` 1

    -- given some event store (source + sink)
    -- lets configure a rotated event store that rotates after x events
    -- forall y > 0: put x*y+1 events
    -- load all events returns a suffix of put events with length <= x
    prop "rotates after configured number of events" $
      \(Positive x, Positive y) -> do
        mockEventStore <- createMockEventStore
        let rotationConfig = RotateAfter x
        let s0 :: [TrivialEvent]
            s0 = []
        let aggregator :: [TrivialEvent] -> TrivialEvent -> [TrivialEvent]
            aggregator s e = e : s
        let checkpointer :: [TrivialEvent] -> EventId -> UTCTime -> TrivialEvent
            checkpointer s _ _ = trivialCheckpoint s
        rotatingEventStore <- newRotatedEventStore rotationConfig s0 aggregator checkpointer mockEventStore
        let EventStore{eventSource, eventSink = EventSink{putEvent}} = rotatingEventStore
        let totalEvents = toInteger x * y + 1
        let events = TrivialEvent . fromInteger <$> [1 .. totalEvents]
        forM_ events putEvent
        currentHistory <- getEvents eventSource
        let expectRotated = events
        let expectRemaining :: [TrivialEvent] = []
        let expectedCurrentHistory = trivialCheckpoint expectRotated : expectRemaining
        expectedCurrentHistory `shouldBe` currentHistory

    -- forall y. y > 0 && y < x: put x+y events (= ensures rotation)
    -- checkpoint of first x + 1 of events === load first event
    prop "puts checkpoint event as first event" $
      \(Positive y, Positive delta) -> do
        let x = y + delta
        mockEventStore <- createMockEventStore
        let rotationConfig = RotateAfter x
        let s0 :: [TrivialEvent]
            s0 = []
        let aggregator :: [TrivialEvent] -> TrivialEvent -> [TrivialEvent]
            aggregator s e = e : s
        let checkpointer :: [TrivialEvent] -> EventId -> UTCTime -> TrivialEvent
            checkpointer s _ _ = trivialCheckpoint s
        rotatingEventStore <- newRotatedEventStore rotationConfig s0 aggregator checkpointer mockEventStore
        let EventStore{eventSource, eventSink = EventSink{putEvent}} = rotatingEventStore
        let totalEvents = toInteger x + toInteger y
        let events = TrivialEvent . fromInteger <$> [1 .. totalEvents]
        forM_ events putEvent
        currentHistory <- getEvents eventSource
        let expectRotated = take (fromInteger $ toInteger x + 1) events
        trivialCheckpoint expectRotated `shouldBe` List.head currentHistory

    prop "a restarted and non-restarted store have consistent rotation" $
      \(Positive x, ChunkedEvents chunks) -> do
        let rotationConfig = RotateAfter x
        let s0 :: [TrivialEvent]
            s0 = []
        let aggregator :: [TrivialEvent] -> TrivialEvent -> [TrivialEvent]
            aggregator s e = e : s
        let checkpointer :: [TrivialEvent] -> EventId -> UTCTime -> TrivialEvent
            checkpointer s _ _ = trivialCheckpoint s
        failAfter 10 $ do
          -- run restarted in chunks
          mockEventStore <- createMockEventStore
          EventStore{eventSource = restartedEventSource} <-
            foldM
              ( \store chunk -> do
                  rotated <- newRotatedEventStore rotationConfig s0 aggregator checkpointer store
                  let EventStore{eventSink = EventSink{putEvent}} = rotated
                  forM_ chunk putEvent
                  pure rotated
              )
              mockEventStore
              chunks
          -- run non-restarted full
          mockEventStore' <- createMockEventStore
          rotated' <- newRotatedEventStore rotationConfig s0 aggregator checkpointer mockEventStore'
          let EventStore{eventSource = nonRestartedEventSource, eventSink = EventSink{putEvent}} = rotated'
          let events = concat chunks
          forM_ events putEvent
          -- stored events should yield consistent checkpoint event ids
          restartedHistory <- getEvents restartedEventSource
          nonRestartedHistory <- getEvents nonRestartedEventSource
          getEventId (List.last restartedHistory) `shouldBe` getEventId (List.last nonRestartedHistory)

newtype TrivialEvent = TrivialEvent Word64
  deriving newtype (Num, Show, Eq)

newtype ChunkedEvents = ChunkedEvents [[TrivialEvent]]
  deriving stock (Show)

instance Arbitrary ChunkedEvents where
  arbitrary = sized $ \n -> do
    -- ensure at least one event
    let total = fromInteger . toInteger $ 1 `max` n
    let events = map TrivialEvent [1 .. total]
    chunks <- chunkRandomly (events, [])
    pure (ChunkedEvents chunks)
   where
    chunkRandomly :: ([a], [[a]]) -> Gen [[a]]
    chunkRandomly = \case
      ([], acc) -> pure (reverse acc)
      (xs, acc) -> do
        -- allow random-sized chunks, including empty ones
        chunkSize <- choose (0, length xs)
        let (chunk, rest) = splitAt chunkSize xs
        chunkRandomly (rest, chunk : acc)

instance HasEventId TrivialEvent where
  getEventId (TrivialEvent w) = w

trivialCheckpoint :: [TrivialEvent] -> TrivialEvent
trivialCheckpoint = sum

mkAggregator :: IsChainState tx => NodeState tx -> StateEvent tx -> NodeState tx
mkAggregator s StateEvent{stateChanged} = aggregateNodeState s stateChanged
