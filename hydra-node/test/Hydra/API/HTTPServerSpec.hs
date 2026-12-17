module Hydra.API.HTTPServerSpec where

import Hydra.Prelude hiding (delete, get)
import Test.Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import Cardano.Binary (decodeFull', serialize')
import Control.Concurrent.STM (newTChanIO, writeTChan)
import Control.Lens ((^?))
import Control.Tracer.JSON (nullTracer)
import Data.Aeson (Result (Error, Success), eitherDecode, encode, fromJSON, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Lens (key, nth)
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as Text
import Hydra.API.ClientInput (ClientInput (..))
import Hydra.API.HTTPServer (
  DraftCommitTxRequest (..),
  DraftCommitTxResponse (..),
  OperationTimedOut,
  SideLoadSnapshotRequest (..),
  SubmitL2TxRequest (..),
  SubmitL2TxResponse (..),
  SubmitTxRequest (..),
  TransactionSubmitted (..),
  httpApp,
 )
import Hydra.API.ServerOutput (ClientMessage (..), CommitInfo (..), DecommitInvalidReason (..), ServerOutput (..), TimedServerOutput (..), getConfirmedSnapshot, getSeenSnapshot, getSnapshotUtxo)
import Hydra.API.ServerSpec (dummyChainHandle)
import Hydra.Cardano.Api (
  UTxO,
  calculateMinimumUTxO,
  fromCtxUTxOTxOut,
  lovelaceToValue,
  mkTxOutDatumInline,
  modifyTxOutDatum,
  renderTxIn,
  serialiseToTextEnvelope,
  shelleyBasedEra,
  pattern ReferenceScriptNone,
  pattern TxOut,
  pattern TxOutDatumNone,
 )
import Hydra.Chain (Chain, PostTxError (..), draftDepositTx, submitTx)
import Hydra.Chain.Direct.Handlers (rejectLowDeposits)
import Hydra.HeadLogic.Error (SideLoadRequirementFailure (..))
import Hydra.HeadLogic.State (ClosedState (..), HeadState (..), SeenSnapshot (..))
import Hydra.HeadLogicSpec (inIdleState, inUnsyncedIdleState, zeroChainPointTime)
import Hydra.JSONSchema (SchemaSelector, prop_validateJSONSchema, validateJSON, withJsonSpecifications)
import Hydra.Ledger (ValidationError (..))
import Hydra.Ledger.Cardano (Tx)
import Hydra.Ledger.Simple (SimpleTx (..))
import Hydra.Network (StallReason (..))
import Hydra.Node.State (NodeState (..))
import Hydra.Tx (ConfirmedSnapshot (..), HeadId)
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.Crypto (MultiSignature)
import Hydra.Tx.IsTx (TxIdType, UTxOType, txId)
import Hydra.Tx.Snapshot (Snapshot (..))
import Hydra.UserValidationRules (PolicyViolation (..))
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import Test.Aeson.GenericSpecs (roundtripAndGoldenSpecs)
import Test.Hspec.Wai (MatchBody (..), ResponseMatcher (matchBody, matchHeaders), delete, get, post, shouldRespondWith, with, (<:>))
import Test.Hspec.Wai qualified as Wai
import Test.Hspec.Wai.Internal (withApplication)
import Test.Hydra.API.HTTPServer ()
import Test.Hydra.Chain.Direct.State ()
import Test.Hydra.Ledger.Simple (utxoRefs)
import Test.Hydra.Node.Fixture (testEnvironment)
import Test.Hydra.Tx.Fixture (defaultPParams, pparams)
import Test.Hydra.Tx.Gen (genDatum, genTxOut, genTxOutWithReferenceScript, genUTxOAdaOnlyOfSize)
import Test.QuickCheck (
  choose,
  counterexample,
  cover,
  forAll,
  generate,
  property,
  withMaxSuccess,
  (===),
 )

spec :: Spec
spec = do
  parallel $ do
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized (DraftCommitTxResponse Tx)))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized (DraftCommitTxRequest Tx)))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized (SubmitTxRequest Tx)))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized TransactionSubmitted))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized (SideLoadSnapshotRequest Tx)))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized (HeadState Tx)))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized (NodeState Tx)))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized SubmitL2TxResponse))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized (SubmitL2TxRequest Tx)))
    roundtripAndGoldenSpecs (Proxy @(ReasonablySized OperationTimedOut))

    prop "Validate /commit publish api schema" $
      prop_validateJSONSchema @(DraftCommitTxRequest Tx) "api.json" $
        key "components" . key "messages" . key "DraftCommitTxRequest" . key "payload"

    prop "Validate /commit subscribe api schema" $
      prop_validateJSONSchema @(DraftCommitTxResponse Tx) "api.json" $
        key "components" . key "messages" . key "DraftCommitTxResponse" . key "payload"

    prop "Validate /cardano-transaction publish api schema" $
      prop_validateJSONSchema @(SubmitTxRequest Tx) "api.json" $
        key "channels"
          . key "/cardano-transaction"
          . key "publish"
          . key "message"
          . key "payload"

    prop "Validate /cardano-transaction subscribe api schema" $
      prop_validateJSONSchema @TransactionSubmitted "api.json" $
        key "channels"
          . key "/cardano-transaction"
          . key "subscribe"
          . key "message"
          . key "oneOf"
          . nth 0
          . key "payload"

    prop "Validate /decommit publish api schema" $
      prop_validateJSONSchema @Tx "api.json" $
        key "channels"
          . key "/decommit"
          . key "publish"
          . key "message"

    prop "Validate /decommit subscribe api schema" $
      prop_validateJSONSchema @Text "api.json" $
        key "channels"
          . key "/decommit"
          . key "subscribe"
          . key "message"

    prop "Validate /commit publish api schema" $
      prop_validateJSONSchema @Text "api.json" $
        key "channels"
          . key "/commit"
          . key "publish"
          . key "message"

    prop "Validate /commit subscribe api schema" $
      prop_validateJSONSchema @Text "api.json" $
        key "channels"
          . key "/commit"
          . key "subscribe"
          . key "message"

    prop "Validate /commits publish api schema" $
      prop_validateJSONSchema @Text "api.json" $
        key "channels"
          . key "/commits"
          . key "publish"
          . key "message"

    prop "Validate /commits subscribe api schema" $
      prop_validateJSONSchema @Text "api.json" $
        key "channels"
          . key "/commits"
          . key "subscribe"
          . key "message"

    prop "Validate /commits/tx-id publish api schema" $
      prop_validateJSONSchema @Text "api.json" $
        key "channels"
          . key "/commits/tx-id"
          . key "publish"
          . key "message"

    prop "Validate /commits/tx-id subscribe api schema" $
      prop_validateJSONSchema @Text "api.json" $
        key "channels"
          . key "/commits/tx-id"
          . key "subscribe"
          . key "message"

    prop "Validate /snapshot publish api schema" $
      prop_validateJSONSchema @(SideLoadSnapshotRequest Tx) "api.json" $
        key "components" . key "messages" . key "SideLoadSnapshotRequest" . key "payload"

    prop "Validate /snapshot subscribe api schema" $
      prop_validateJSONSchema @(ConfirmedSnapshot Tx) "api.json" $
        key "components" . key "schemas" . key "ConfirmedSnapshot"

    prop "Validate /head publish api schema" $
      prop_validateJSONSchema @Text "api.json" $
        key "channels"
          . key "/head"
          . key "publish"
          . key "message"

    prop "Validate /head subscribe api schema" $
      prop_validateJSONSchema @(HeadState Tx) "api.json" $
        key "channels"
          . key "/head"
          . key "subscribe"
          . key "message"

    prop "Validate /transaction publish api schema" $
      prop_validateJSONSchema @(SubmitL2TxRequest Tx) "api.json" $
        key "channels"
          . key "/transaction"
          . key "publish"
          . key "message"
          . key "payload"

    prop "Validate /transaction subscribe api schema" $
      prop_validateJSONSchema @SubmitL2TxResponse "api.json" $
        key "components"
          . key "schemas"
          . key "SubmitL2TxResponse"

    apiServerSpec
    describe "SubmitTxRequest accepted tx formats" $ do
      prop "accepts json encoded transaction" $
        forAll (arbitrary @Tx) $ \tx ->
          let json = toJSON tx
           in case fromJSON @(SubmitTxRequest Tx) json of
                Success{} -> property True
                Error e -> counterexample (toString $ toText e) $ property False
      prop "accepts transaction encoded as TextEnvelope" $
        forAll (arbitrary @Tx) $ \tx ->
          let json = toJSON $ serialiseToTextEnvelope Nothing tx
           in case fromJSON @(SubmitTxRequest Tx) json of
                Success{} -> property True
                Error e -> counterexample (toString $ toText e) $ property False

apiServerSpec :: Spec
apiServerSpec = do
  describe "API should respond correctly" $ do
    let cantCommit = pure CannotCommit
        getPendingDeposits :: IO [tx]
        getPendingDeposits = pure []

        putClientInput :: ClientInput tx -> IO ()
        putClientInput = const (pure ())
        getNodeState = pure inIdleState
    describe "GET /protocol-parameters" $ do
      responseChannel <- runIO newTChanIO
      with
        ( return $
            httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              getNodeState
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
        )
        $ do
          it "matches schema" $
            withJsonSpecifications $ \schemaDir -> do
              get "/protocol-parameters"
                `shouldRespondWith` 200
                  { matchBody =
                      matchValidJSON
                        (schemaDir </> "api.json")
                        (key "components" . key "messages" . key "ProtocolParameters" . key "payload")
                  }
          it "responds given parameters" $
            get "/protocol-parameters"
              `shouldRespondWith` 200
                { matchBody = matchJSON defaultPParams
                }

    describe "GET /config" $ do
      let configDoc = object ["node-id" .= ("test-node" :: Text)]
      responseChannel <- runIO newTChanIO
      with
        ( return $
            httpApp @SimpleTx
              nullTracer
              configDoc
              dummyChainHandle
              testEnvironment
              defaultPParams
              getNodeState
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
        )
        $ do
          it "returns the config doc verbatim" $
            get "/config"
              `shouldRespondWith` 200
                { matchBody = matchJSON configDoc
                }

    describe "GET /head" $ do
      responseChannel <- runIO newTChanIO
      prop "responds correctly" $ \nodeState -> do
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure nodeState)
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            get "/head"
              `shouldRespondWith` 200{matchBody = matchJSON (headState nodeState)}
      responseChannelSimpleTx <- runIO newTChanIO
      prop "ok response matches schema" $ \nodeState -> do
        let isIdle = case headState nodeState of
              Idle{} -> True
              _ -> False
        let isOpen = case headState nodeState of
              Open{} -> True
              _ -> False
        let isClosed = case headState nodeState of
              Closed{} -> True
              _ -> False
        withMaxSuccess 20
          . cover 1 isIdle "IdleState"
          . cover 1 isOpen "OpenState"
          . cover 1 isClosed "ClosedState"
          . withJsonSpecifications
          $ \schemaDir -> do
            withApplication
              ( httpApp @Tx
                  nullTracer
                  Aeson.Null
                  dummyChainHandle
                  testEnvironment
                  defaultPParams
                  (pure nodeState)
                  cantCommit
                  getPendingDeposits
                  putClientInput
                  300
                  responseChannelSimpleTx
              )
              $ do
                get "/head"
                  `shouldRespondWith` 200
                    { matchBody =
                        matchValidJSON
                          (schemaDir </> "api.json")
                          (key "channels" . key "/head" . key "subscribe" . key "message")
                    }
    describe "GET /snapshot/last-seen" $ do
      responseChannel <- runIO newTChanIO
      prop "responds correctly" $ \nodeState -> do
        let seenSnapshot :: SeenSnapshot SimpleTx = getSeenSnapshot (headState nodeState)
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure nodeState)
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            get "/snapshot/last-seen"
              `shouldRespondWith` 200{matchBody = matchJSON seenSnapshot}
    describe "GET /snapshot" $ do
      responseChannel <- runIO newTChanIO
      prop "responds correctly" $ \nodeState -> do
        let confirmedSnapshot :: Maybe (ConfirmedSnapshot SimpleTx) = getConfirmedSnapshot (headState nodeState)
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure nodeState)
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            get "/snapshot"
              `shouldRespondWith` case confirmedSnapshot of
                Nothing -> 404
                Just confirmedSn -> 200{matchBody = matchJSON confirmedSn}
      responseChannelSimpleTx <- runIO newTChanIO
      prop "ok response matches schema" $ \(closedState :: ClosedState tx) -> do
        withMaxSuccess 4
          . withJsonSpecifications
          $ \schemaDir -> do
            withApplication
              ( httpApp @Tx
                  nullTracer
                  Aeson.Null
                  dummyChainHandle
                  testEnvironment
                  defaultPParams
                  (pure NodeInSync{headState = Closed closedState, deposits = mempty, headPolicies = Nothing, chainPointTime = zeroChainPointTime})
                  cantCommit
                  getPendingDeposits
                  putClientInput
                  300
                  responseChannelSimpleTx
              )
              $ do
                get "/snapshot"
                  `shouldRespondWith` 200
                    { matchBody =
                        matchValidJSON
                          (schemaDir </> "api.json")
                          (key "channels" . key "/snapshot" . key "subscribe" . key "message" . key "payload")
                    }

    describe "POST /snapshot" $ do
      it "returns 202 on timeout" $ do
        responseChannel <- newTChanIO
        let reqGen = generate (arbitrary @(SideLoadSnapshotRequest SimpleTx))
        request <- reqGen
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              cantCommit
              getPendingDeposits
              putClientInput
              0
              responseChannel
          )
          $ do
            post "/snapshot" (Aeson.encode request) `shouldRespondWith` 202

      it "returns 200 on SnapshotSideLoaded" $ do
        responseChannel <- newTChanIO
        let reqGen = generate (arbitrary @(SideLoadSnapshotRequest SimpleTx))
        request <- reqGen
        now' <- getCurrentTime
        let event =
              TimedServerOutput
                { output = SnapshotSideLoaded{headId = generateWith arbitrary 42, snapshotNumber = 7}
                , seq = 0
                , time = now'
                }
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              cantCommit
              getPendingDeposits
              (const $ atomically $ writeTChan responseChannel (Left event))
              10
              responseChannel
          )
          $ do
            post "/snapshot" (Aeson.encode request) `shouldRespondWith` 200

      it "returns 400 on CommandFailed" $ do
        responseChannel <- newTChanIO
        let reqGen = generate (arbitrary @(SideLoadSnapshotRequest SimpleTx))
        SideLoadSnapshotRequest snapshot <- reqGen
        let clientFailed = Right (CommandFailed{clientInput = SideLoadSnapshot snapshot, state = headState inIdleState})
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              cantCommit
              getPendingDeposits
              (const $ atomically $ writeTChan responseChannel clientFailed)
              10
              responseChannel
          )
          $ do
            post "/snapshot" (Aeson.encode (SideLoadSnapshotRequest snapshot)) `shouldRespondWith` 400

      it "returns 400 with side-load failure details" $ do
        responseChannel <- newTChanIO
        let reqGen = generate (arbitrary @(SideLoadSnapshotRequest SimpleTx))
        SideLoadSnapshotRequest snapshot <- reqGen
        let requirementFailure :: SideLoadRequirementFailure SimpleTx = SideLoadSnNumberInvalid{requestedSn = 7, lastSeenSn = 760}
        let clientFailed = SideLoadSnapshotRejected{clientInput = SideLoadSnapshot snapshot, requirementFailure}
        let expectedBody =
              object
                [ "tag" .= Aeson.String "SideLoadSnNumberInvalid"
                , "requestedSn" .= (7 :: Int)
                , "lastSeenSn" .= (760 :: Int)
                ]
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              cantCommit
              getPendingDeposits
              (const $ atomically $ writeTChan responseChannel (Right clientFailed))
              10
              responseChannel
          )
          $ do
            post "/snapshot" (Aeson.encode (SideLoadSnapshotRequest snapshot))
              `shouldRespondWith` 400{matchBody = matchJSON expectedBody}

      -- The body is built by hand rather than by encoding a
      -- Haskell value: encoding an oversized 'Snapshot' forces its accumulator
      -- and would throw inside the test itself.
      it "returns 400 for a snapshot above the accumulator limit, without enqueuing it" $ do
        responseChannel <- newTChanIO
        enqueued <- newIORef ([] :: [ClientInput SimpleTx])
        signatures <- generate (arbitrary @(MultiSignature (Snapshot SimpleTx)))
        headId <- generate (arbitrary @HeadId)
        let bigCount = Accumulator.maxAccumulatorSize + 1
            expectedFailure =
              object
                [ "tag" .= Aeson.String "SideLoadUTxOSetTooLarge"
                , "utxoCount" .= bigCount
                , "maxAllowed" .= Accumulator.maxAccumulatorSize
                ]
            body =
              object
                [ "tag" .= Aeson.String "ConfirmedSnapshot"
                , "snapshot"
                    .= object
                      [ "headId" .= headId
                      , "version" .= (0 :: Int)
                      , "number" .= (1 :: Int)
                      , "confirmed" .= ([] :: [SimpleTx])
                      , "utxo" .= utxoRefs [1 .. fromIntegral bigCount]
                      ]
                , "signatures" .= signatures
                ]
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              cantCommit
              getPendingDeposits
              (\input -> modifyIORef' enqueued (input :))
              10
              responseChannel
          )
          $ do
            -- Assert on the body, not just the status: a malformed payload would
            -- also give 400 with nothing enqueued, which would make this test
            -- pass without exercising the size check at all.
            post "/snapshot" (Aeson.encode body)
              `shouldRespondWith` 400{matchBody = matchJSON expectedFailure}
        -- The security assertion: the node's event loop never sees it, so
        -- nothing can force the accumulator -- not the tracer, not the
        -- rejection that would echo the input back, not signature verification.
        readIORef enqueued `shouldReturn` []

      it "returns 503 on RejectedInputBecauseUnsynced" $ do
        responseChannel <- newTChanIO
        let reqGen = generate (arbitrary @(SideLoadSnapshotRequest SimpleTx))
        SideLoadSnapshotRequest snapshot <- reqGen
        let clientFailed = RejectedInputBecauseUnsynced{clientInput = SideLoadSnapshot snapshot, drift = 10}
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inUnsyncedIdleState)
              cantCommit
              getPendingDeposits
              (const $ atomically $ writeTChan responseChannel (Right clientFailed))
              10
              responseChannel
          )
          $ do
            post "/snapshot" (Aeson.encode (SideLoadSnapshotRequest snapshot)) `shouldRespondWith` 503

    describe "GET /snapshot/utxo" $ do
      responseChannel <- runIO newTChanIO
      prop "responds correctly" $ \nodeState -> do
        let utxo :: Maybe (UTxOType SimpleTx) = getSnapshotUtxo (headState nodeState)
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure nodeState)
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            get "/snapshot/utxo"
              `shouldRespondWith` case utxo of
                Nothing -> 404
                Just u -> 200{matchBody = matchJSON u}
      responseChannelSimpleTx <- runIO newTChanIO
      prop "ok response matches schema" $ \nodeState -> do
        let mUTxO = getSnapshotUtxo (headState nodeState)
            utxo :: UTxOType Tx = fromMaybe mempty mUTxO
        withMaxSuccess 4
          . cover 1 (UTxO.null utxo) "empty"
          . cover 1 (not $ UTxO.null utxo) "non empty"
          . withJsonSpecifications
          $ \schemaDir -> do
            withApplication
              ( httpApp @Tx
                  nullTracer
                  Aeson.Null
                  dummyChainHandle
                  testEnvironment
                  defaultPParams
                  (pure nodeState)
                  cantCommit
                  getPendingDeposits
                  putClientInput
                  300
                  responseChannelSimpleTx
              )
              $ do
                get "/snapshot/utxo"
                  `shouldRespondWith` case mUTxO of
                    Nothing -> 404
                    Just _ ->
                      200
                        { matchBody =
                            matchValidJSON
                              (schemaDir </> "api.json")
                              (key "channels" . key "/snapshot/utxo" . key "subscribe" . key "message" . key "payload")
                        }

      prop "has inlineDatumRaw" $ \(i, closedState) ->
        forAll genTxOut $ \o -> do
          let o' = modifyTxOutDatum (const $ mkTxOutDatumInline (123 :: Integer)) o
          let utxo' :: UTxOType Tx = UTxO.fromList [(i, o')]
              ClosedState{confirmedSnapshot} = closedState
              confirmedSnapshot' =
                case confirmedSnapshot of
                  InitialSnapshot{headId} -> InitialSnapshot{headId}
                  ConfirmedSnapshot{snapshot, signatures} ->
                    let Snapshot{headId, version, number, confirmed, utxoToCommit, utxoToDecommit, depositTxId, accumulator, appliedAccumulator} = snapshot
                        snapshot' = Snapshot{headId, version, number, confirmed, utxo = utxo', utxoToCommit, utxoToDecommit, depositTxId, accumulator, appliedAccumulator}
                     in ConfirmedSnapshot{snapshot = snapshot', signatures}
              closedState' = closedState{confirmedSnapshot = confirmedSnapshot'}
          withApplication
            ( httpApp @Tx
                nullTracer
                Aeson.Null
                dummyChainHandle
                testEnvironment
                defaultPParams
                (pure NodeInSync{headState = Closed closedState', deposits = mempty, headPolicies = Nothing, chainPointTime = zeroChainPointTime})
                cantCommit
                getPendingDeposits
                putClientInput
                300
                responseChannelSimpleTx
            )
            $ do
              get "/snapshot/utxo"
                `shouldRespondWith` 200
                  { matchBody = MatchBody $ \_ body ->
                      let hasInlineDatum = isJust (body ^? key (fromString $ Text.unpack $ renderTxIn i) . key "inlineDatumRaw")
                       in if body == "{}" || hasInlineDatum
                            then Nothing
                            else Just $ "\ninlineDatumRaw not found in body:\n" <> show body
                  }

    -- The list is served straight from the caller's read model, so a client
    -- polling for its own deposit sees exactly what that model holds. Where
    -- the list comes from is 'Hydra.API.Server': the pending view of the
    -- 'NodeState' aggregate.
    describe "GET /commits" $ do
      responseChannel <- runIO newTChanIO
      -- The head state plays no part here: the handler serves the list as-is.
      let anyHeadState = Open (generateWith arbitrary 42)
      prop "responds with the pending deposit transaction ids" $ \(pendingTxIds :: [TxIdType Tx]) ->
        withApplication
          ( httpApp @Tx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure NodeInSync{headState = anyHeadState, deposits = mempty, headPolicies = Nothing, chainPointTime = zeroChainPointTime})
              cantCommit
              (pure pendingTxIds)
              putClientInput
              300
              responseChannel
          )
          $ get "/commits"
            `shouldRespondWith` 200
              { matchBody = MatchBody $ \_ body ->
                  if Aeson.decode body == Just pendingTxIds
                    then Nothing
                    else Just $ "\nexpected " <> show pendingTxIds <> " in body:\n" <> show body
              }

    -- TODO: change API to POST /deposits
    describe "POST /commit" $ do
      let getHeadId = pure $ IncrementalCommit (generateWith arbitrary 42)
      let openHeadState = Open (generateWith arbitrary 42)
      responseChannel <- runIO newTChanIO
      let workingChainHandle =
            dummyChainHandle
              { draftDepositTx = \_ _ _ _ _ _ -> do
                  tx <- generate $ arbitrary @Tx
                  pure $ Right tx
              }
      prop "responds on valid requests" $ \(request :: DraftCommitTxRequest Tx) ->
        withApplication
          ( httpApp
              nullTracer
              Aeson.Null
              workingChainHandle
              testEnvironment
              defaultPParams
              (pure NodeInSync{headState = openHeadState, deposits = mempty, headPolicies = Nothing, chainPointTime = zeroChainPointTime})
              getHeadId
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            post "/commit" (Aeson.encode request)
              `shouldRespondWith` 200

      prop "responds 400 when deposit is too large to increment" $ \(request :: DraftCommitTxRequest Tx) ->
        withApplication
          ( httpApp
              nullTracer
              Aeson.Null
              ( dummyChainHandle
                  { draftDepositTx = \_ _ _ _ _ _ ->
                      pure $
                        Left
                          DepositTooLarge
                            { estimatedTxSize = 20000
                            , maximumTxSize = 16384
                            , estimatedValueSize = 6000
                            , maximumValueSize = 5000
                            }
                  }
              )
              testEnvironment
              defaultPParams
              (pure NodeInSync{headState = openHeadState, deposits = mempty, headPolicies = Nothing, chainPointTime = zeroChainPointTime})
              getHeadId
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            post "/commit" (Aeson.encode request)
              `shouldRespondWith` 400

      prop "reject deposits with less than min ADA" $ do
        forAll (genUTxOAdaOnlyOfSize 1) $ \(utxo :: UTxO) -> do
          let result = rejectLowDeposits pparams utxo
          case result of
            Left DepositTooLow{providedValue, minimumValue} ->
              property $
                minimumValue >= providedValue
                  & counterexample ("Minimum value: " <> show minimumValue <> " Provided value: " <> show providedValue)
            _ -> property True

      -- The props above use ada-only outputs, whose minimum is the floor. A
      -- datum and a reference script both add bytes and so raise the minimum,
      -- which is what a client committing a script output actually trips over.
      prop "rejects a deposit whose datum and reference script raise the minimum" $
        forAll genTxOutWithReferenceScript $ \o ->
          forAll genDatum $ \d ->
            forAll arbitrary $ \i ->
              let TxOut addr _ _ refScript = o
                  -- Floor for an ada-only output at the same address: any
                  -- output carrying a datum and a reference script on top needs
                  -- strictly more, so paying only the floor must be rejected.
                  bare = TxOut addr mempty TxOutDatumNone ReferenceScriptNone
                  floorValue = calculateMinimumUTxO shelleyBasedEra pparams (fromCtxUTxOTxOut bare)
                  decorated = TxOut addr (lovelaceToValue floorValue) d refScript
               in case rejectLowDeposits pparams (UTxO.singleton i decorated) of
                    Left DepositTooLow{providedValue, minimumValue} ->
                      property (providedValue < minimumValue)
                        & counterexample ("provided " <> show providedValue <> " minimum " <> show minimumValue)
                    other ->
                      property False
                        & counterexample ("expected DepositTooLow, got " <> show other)

      -- A deposit is fine exactly when each of its outputs is fine on its own.
      -- Check the whole-UTxO verdict against checking every output individually:
      -- if the walk ever compared one output's ada to another output's minimum,
      -- the two would disagree. Uses several outputs so such a mix-up can show.
      prop "rejects a multi-output deposit exactly when some output alone is rejected" $
        forAll (choose (1, 20) >>= genUTxOAdaOnlyOfSize) $ \(utxo :: UTxO) ->
          let outputs = UTxO.toList utxo
              eachOutputOk =
                all (\(i, o) -> isRight (rejectLowDeposits pparams (UTxO.singleton i o))) outputs
           in isRight (rejectLowDeposits pparams utxo) === eachOutputOk
                & counterexample ("UTxO size: " <> show (length outputs))

    describe "POST /transaction" $ do
      let mkReq :: SimpleTx -> LBS.ByteString
          mkReq tx = encode $ SubmitL2TxRequest tx
          testTx = SimpleTx 42 mempty mempty
          testHeadId = generateWith arbitrary 42
      now <- runIO getCurrentTime

      prop "returns 202 Accepted on timeout" $ do
        responseChannel <- newTChanIO
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ pure ())
              0
              responseChannel
          )
          $ do
            post "/transaction" (mkReq testTx) `shouldRespondWith` 202

      prop "returns 200 OK on confirmed snapshot" $ do
        responseChannel <- newTChanIO
        let utxo' = mempty
            accumulator = Accumulator.buildFromUTxO utxo'
            snapshot =
              Snapshot
                { headId = testHeadId
                , version = 1
                , number = 7
                , confirmed = [testTx]
                , utxo = utxo'
                , utxoToCommit = mempty
                , utxoToDecommit = mempty
                , depositTxId = Nothing
                , accumulator
                , appliedAccumulator = accumulator
                }
            event =
              TimedServerOutput
                { output = SnapshotConfirmed{snapshot = snapshot, signatures = mempty, headId = testHeadId}
                , seq = 0
                , time = now
                }
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Left event))
              10
              responseChannel
          )
          $ do
            post "/transaction" (mkReq testTx) `shouldRespondWith` 200

      prop "returns 400 Bad Request on invalid tx" $ do
        responseChannel <- newTChanIO
        let validationError = ValidationError "some error"
            event =
              TimedServerOutput
                { output =
                    TxInvalid
                      { headId = testHeadId
                      , utxo = mempty
                      , transaction = testTx
                      , validationError = validationError
                      }
                , seq = 0
                , time = now
                }
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Left event))
              10
              responseChannel
          )
          $ do
            post "/transaction" (mkReq testTx) `shouldRespondWith` 400

      it "returns a structured policy error with 400 Bad Request" $ do
        responseChannel <- newTChanIO
        let validationError = PolicyValidationError (MaxUTxOCountExceeded 2 1)
            event =
              TimedServerOutput
                { output =
                    TxInvalid
                      { headId = testHeadId
                      , utxo = mempty
                      , transaction = testTx
                      , validationError = validationError
                      }
                , seq = 0
                , time = now
                }
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Left event))
              10
              responseChannel
          )
          $ do
            post "/transaction" (mkReq testTx) `shouldRespondWith` 400{matchBody = matchJSON (SubmitTxPolicyInvalidResponse $ MaxUTxOCountExceeded 2 1)}

      prop "returns 503 on RejectedInputBecauseUnsynced" $ do
        responseChannel <- newTChanIO
        let clientFailed = RejectedInputBecauseUnsynced{clientInput = NewTx testTx, drift = 10}
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inUnsyncedIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Right clientFailed))
              10
              responseChannel
          )
          $ do
            post "/transaction" (mkReq testTx) `shouldRespondWith` 503
      prop "returns 503 on RejectedInputBecauseBroadcastStalled" $ do
        responseChannel <- newTChanIO
        let clientFailed = RejectedInputBecauseBroadcastStalled{clientInput = NewTx testTx, pendingBroadcasts = 42, stallReason = NoProgress}
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inUnsyncedIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Right clientFailed))
              10
              responseChannel
          )
          $ do
            post "/transaction" (mkReq testTx) `shouldRespondWith` 503

    describe "POST /decommit" $ do
      it "returns 202 on timeout" $ do
        responseChannel <- newTChanIO
        let tx = SimpleTx 1 mempty mempty
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ pure ())
              0
              responseChannel
          )
          $ do
            post "/decommit" (encode tx) `shouldRespondWith` 202

      it "returns 200 on DecommitFinalized" $ do
        responseChannel <- newTChanIO
        let tx = SimpleTx 1 mempty mempty
        now' <- getCurrentTime
        let event =
              TimedServerOutput
                { output = DecommitFinalized{headId = generateWith arbitrary 42, distributedUTxO = mempty}
                , seq = 0
                , time = now'
                }
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Left event))
              10
              responseChannel
          )
          $ do
            post "/decommit" (encode tx) `shouldRespondWith` 200

      it "returns 400 on DecommitInvalid or CommandFailed" $ do
        responseChannel <- newTChanIO
        let tx = SimpleTx 1 mempty mempty
        now' <- getCurrentTime
        let invalid =
              TimedServerOutput
                { output = DecommitInvalid{headId = generateWith arbitrary 42, decommitTx = tx, decommitInvalidReason = DecommitAlreadyInFlight (txId tx)}
                , seq = 0
                , time = now'
                }
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Left invalid))
              10
              responseChannel
          )
          $ do
            post "/decommit" (encode tx) `shouldRespondWith` 400

      it "returns 503 on RejectedInputBecauseUnsynced" $ do
        responseChannel <- newTChanIO
        let tx = SimpleTx 1 mempty mempty
        let clientFailed = RejectedInputBecauseUnsynced{clientInput = Decommit tx, drift = 10}
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inUnsyncedIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Right clientFailed))
              10
              responseChannel
          )
          $ do
            post "/decommit" (encode tx) `shouldRespondWith` 503

      it "returns 503 on RejectedInputBecauseBroadcastStalled" $ do
        responseChannel <- newTChanIO
        let tx = SimpleTx 1 mempty mempty
        let clientFailed = RejectedInputBecauseBroadcastStalled{clientInput = Decommit tx, pendingBroadcasts = 42, stallReason = BacklogFull}
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inUnsyncedIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Right clientFailed))
              10
              responseChannel
          )
          $ do
            post "/decommit" (encode tx) `shouldRespondWith` 503

    describe "DELETE /commits/:txid full unencoded TxId" $ do
      it "returns 202 on timeout" $ do
        responseChannel <- newTChanIO
        withApplication
          ( httpApp @Tx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure $ error "Not called")
              (pure CannotCommit)
              (pure [])
              (const $ pure ())
              0
              responseChannel
          )
          $ do
            -- endpoint path formats the txid as JSON in the path; spec helper keeps the path
            delete "/commits/d2c03a20bce36bf86888827f642e69d259ed12c8322a71a9089b057ea81a25ac" `shouldRespondWith` 202

    describe "DELETE /commits/:txid" $ do
      it "returns 400 with the deposit ID and deadline when recovery is too early" $ do
        responseChannel <- newTChanIO
        deadline <- getCurrentTime
        let earlyRecovery = RejectRecoverBeforeDeadline 1 deadline :: ClientMessage SimpleTx
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Right earlyRecovery))
              10
              responseChannel
          )
          $ delete "/commits/1"
            `shouldRespondWith` 400{matchBody = matchJSON earlyRecovery}

      it "ignores an early recovery failure for a different deposit" $ do
        responseChannel <- newTChanIO
        now' <- getCurrentTime
        let unrelatedFailure = RejectRecoverBeforeDeadline 2 now' :: ClientMessage SimpleTx
            recovered = TimedServerOutput{output = CommitRecovered{headId = generateWith arbitrary 42, recoveredUTxO = mempty, recoveredTxId = 1}, seq = 0, time = now'}
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              ( const $ atomically $ do
                  writeTChan responseChannel (Right unrelatedFailure)
                  writeTChan responseChannel (Left recovered)
              )
              10
              responseChannel
          )
          $ delete "/commits/1" `shouldRespondWith` 200

      it "returns 202 on timeout" $ do
        responseChannel <- newTChanIO
        let txidJson = LBS.toStrict (encode (txId (SimpleTx 1 mempty mempty)))
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ pure ())
              0
              responseChannel
          )
          $ do
            -- endpoint path formats the txid as JSON in the path; spec helper keeps the path
            delete ("/commits/" <> txidJson) `shouldRespondWith` 202

      it "returns 200 on CommitRecovered" $ do
        responseChannel <- newTChanIO
        now' <- getCurrentTime
        let event =
              TimedServerOutput
                { output = CommitRecovered{headId = generateWith arbitrary 42, recoveredUTxO = mempty, recoveredTxId = txId (SimpleTx 1 mempty mempty)}
                , seq = 0
                , time = now'
                }
        let txidText = LBS.toStrict (encode (txId (SimpleTx 1 mempty mempty)))
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Left event))
              10
              responseChannel
          )
          $ do
            delete ("/commits/" <> txidText) `shouldRespondWith` 200

      it "returns 503 on RejectedInputBecauseUnsynced" $ do
        responseChannel <- newTChanIO
        let tx = SimpleTx 1 mempty mempty
        let txidText = LBS.toStrict (encode (txId tx))
        let clientFailed = RejectedInputBecauseUnsynced{clientInput = Recover (txId tx), drift = 10}
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure inUnsyncedIdleState)
              (pure CannotCommit)
              (pure [])
              (const $ atomically $ writeTChan responseChannel (Right clientFailed))
              10
              responseChannel
          )
          $ do
            delete ("/commits/" <> txidText) `shouldRespondWith` 503

    describe "CBOR negotiation" $ do
      responseChannel <- runIO newTChanIO

      prop "GET /snapshot/last-seen responds CBOR given Accept: application/cbor" $ \nodeState -> do
        let seenSnapshot :: SeenSnapshot SimpleTx = getSeenSnapshot (headState nodeState)
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure nodeState)
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            Wai.request "GET" "/snapshot/last-seen" [("Accept", "application/cbor")] mempty
              `shouldRespondWith` 200
                { matchHeaders = ["Content-Type" <:> "application/cbor"]
                , matchBody = matchCBOR seenSnapshot
                }

      it "POST /cardano-transaction accepts a CBOR-encoded transaction" $ do
        let tx = SimpleTx 1 mempty mempty
            submittingChainHandle :: Chain SimpleTx IO
            submittingChainHandle = dummyChainHandle{submitTx = const (pure ())}
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              submittingChainHandle
              testEnvironment
              defaultPParams
              getNodeState
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            Wai.request
              "POST"
              "/cardano-transaction"
              [("Content-Type", "application/cbor"), ("Accept", "application/cbor")]
              (LBS.fromStrict $ serialize' tx)
              `shouldRespondWith` 200
                { matchHeaders = ["Content-Type" <:> "application/cbor"]
                , matchBody = matchCBOR TransactionSubmitted
                }

      it "responds 400 given a malformed CBOR body with Content-Type: application/cbor" $ do
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              getNodeState
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            Wai.request
              "POST"
              "/cardano-transaction"
              [("Content-Type", "application/cbor")]
              "not a valid CBOR transaction"
              `shouldRespondWith` 400

      prop "GET /snapshot/last-seen still responds JSON without CBOR headers" $ \nodeState -> do
        let seenSnapshot :: SeenSnapshot SimpleTx = getSeenSnapshot (headState nodeState)
        withApplication
          ( httpApp @SimpleTx
              nullTracer
              Aeson.Null
              dummyChainHandle
              testEnvironment
              defaultPParams
              (pure nodeState)
              cantCommit
              getPendingDeposits
              putClientInput
              300
              responseChannel
          )
          $ do
            get "/snapshot/last-seen"
              `shouldRespondWith` 200
                { matchHeaders = ["Content-Type" <:> "application/json"]
                , matchBody = matchJSON seenSnapshot
                }

-- * Helpers

-- | Create a 'ResponseMatcher' or 'MatchBody' from a JSON serializable value
-- (using their 'IsString' instances).
matchJSON :: (IsString s, ToJSON a) => a -> s
matchJSON = fromString . decodeUtf8 . encode

-- | Create a 'MatchBody' that CBOR-decodes the response body and compares it
-- to an expected value.
matchCBOR :: (Eq a, Show a, FromCBOR a) => a -> MatchBody
matchCBOR expected =
  MatchBody $ \_headers body ->
    case decodeFull' (toStrict body) of
      Left err -> Just $ "failed to decode CBOR body: " <> show err
      Right actual
        | actual == expected -> Nothing
        | otherwise ->
            Just $ "decoded CBOR body: " <> show actual <> "\ndoes not match expected: " <> show expected

-- | Create a 'MatchBody' that validates the returned JSON response against a
-- schema. NOTE: This raises impure exceptions, so only use it in this test
-- suite.
matchValidJSON :: FilePath -> SchemaSelector -> MatchBody
matchValidJSON schemaFile selector =
  MatchBody $ \_headers body ->
    case eitherDecode body of
      Left err -> Just $ "failed to decode body: " <> err
      Right value -> validateJSONPure value
 where
  -- NOTE: Uses unsafePerformIO to create a pure API although we are actually
  -- calling an external program to verify the schema. This is fine, because the
  -- call is referentially transparent and any given invocation of schema file,
  -- selector and value will always yield the same result and can be shared.
  validateJSONPure value =
    unsafePerformIO $ do
      validateJSON schemaFile selector value
      pure Nothing
