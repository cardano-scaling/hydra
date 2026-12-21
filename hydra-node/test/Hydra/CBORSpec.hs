{-# OPTIONS_GHC -Wno-ambiguous-fields #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Tests for the 'ToCBOR' / 'FromCBOR' codecs of hydra-node types.
--
-- Three layers of protection:
--
--   * Unit tests for 'genericToCBOR' / 'genericFromCBOR' pinning down the
--     constructor-name-tagged format they produce (including that newtypes
--     and single-constructor records carry the tag).
--
--   * Roundtrip properties keeping encoder/decoder pairs in sync: adding a
--     constructor without a matching codec (or with fields decoded in the
--     wrong order) fails here.
--
--   * Golden tests locking the concrete byte-level formats, one sample per
--     constructor. These catch changes that roundtrip properties cannot see,
--     e.g. reordering fields in a data declaration of a generically derived
--     codec, or symmetric encoder+decoder drift. If one fails, the change
--     breaks decoding of persisted data (hydra.db) or the API wire format;
--     only delete and regenerate a golden file as a deliberate, documented
--     format change.
module Hydra.CBORSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Binary (decodeFull', serialize')
import Codec.CBOR.Write (toStrictByteString)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Hydra.API.ClientInput (ClientInput)
import Hydra.API.HTTPServer (
  DraftCommitTxRequest,
  DraftCommitTxResponse,
  OperationTimedOut,
  SideLoadSnapshotRequest (..),
  SubmitL2TxRequest,
  SubmitL2TxResponse (..),
  SubmitTxRequest,
  TransactionSubmitted,
 )
import Hydra.API.ServerOutput (
  ApiMessage (..),
  ClientMessage (..),
  DecommitInvalidReason,
  FanoutProgressMode,
  Greetings,
  HeadStatus,
  InvalidInput,
  NetworkInfo,
  ServerOutput,
  TimedServerOutput,
 )
import Hydra.Cardano.Api (ChainPoint (..), NetworkId (..), NetworkMagic (..))
import Hydra.Cardano.Api.Gen ()
import Hydra.Chain (ChainEvent, OnChainTx, PostChainTx, PostTxError)
import Hydra.Chain.ChainState (ChainSlot)
import Hydra.Chain.Direct.State (ChainStateAt)
import Hydra.HeadLogic.Error (RequirementFailure, SideLoadRequirementFailure)
import Hydra.HeadLogic.Outcome (StateChanged (HeadPolicyBound))
import Hydra.HeadLogic.State (FanoutMode, FinalizedState, HeadState (Finalized), OnChainFanoutDatum (..), PartialFanoutState (..), SeenSnapshot)
import Hydra.HeadLogic.StateEvent (StateEvent (..))
import Hydra.Ledger (ValidationError (..))
import Hydra.Ledger.Cardano (Tx)
import Hydra.Ledger.Simple (SimpleChainState, SimpleTx)
import Hydra.Network (Connectivity, Host, NodeId, ProtocolVersion, StallReason, WhichEtcd)
import Hydra.Network.Authenticate (Signed)
import Hydra.Network.Message (Message)
import Hydra.Node.ApiTransactionTimeout (ApiTransactionTimeout)
import Hydra.Node.Environment (Environment (..))
import Hydra.Node.State (ChainPointTime, Deposit, DepositStatus, NodeState (..), SyncedStatus, TrackedDeposit)
import Hydra.Node.UnsyncedPeriod (UnsyncedPeriod)
import Hydra.Tx (ConfirmedSnapshot, HeadId, HeadParameters, HeadSeed, Party, Snapshot (..), SnapshotNumber, SnapshotVersion)
import Hydra.Tx.ContestationPeriod (ContestationPeriod)
import Hydra.Tx.Crypto (MultiSignature, Signature)
import Hydra.Tx.DepositPeriod (DepositPeriod)
import Hydra.Tx.OnChainId (OnChainId)
import Hydra.Tx.Snapshot (snapshotCBORTag, snapshotCBORTagV1)
import Hydra.Tx.Snapshot qualified as Snapshot
import Hydra.UserValidationRules (PolicyViolation (..))
import Test.Hydra.API.ClientInput ()
import Test.Hydra.API.HTTPServer ()
import Test.Hydra.API.ServerOutput ()
import Test.Hydra.CBOR (genGoldenSample, genGoldenSamples, goldenCBOR, roundtripCBOR)
import Test.Hydra.Chain.Direct.State ()
import Test.Hydra.HeadLogic.Outcome ()
import Test.Hydra.HeadLogic.StateEvent ()
import Test.Hydra.Ledger ()
import Test.Hydra.Ledger.Simple ()
import Test.Hydra.Network ()
import Test.Hydra.Network.Authenticate ()
import Test.Hydra.Network.Message ()
import Test.Hydra.Node.ApiTransactionTimeout ()
import Test.Hydra.Node.Environment ()
import Test.Hydra.Node.State ()
import Test.Hydra.Node.UnsyncedPeriod ()
import Test.Hydra.Tx.Gen ()
import Test.QuickCheck (resize, suchThat)
import Test.QuickCheck.Arbitrary.ADT (ADTArbitrary (..), ConstructorArbitraryPair (..), ToADTArbitrary, toADTArbitrary)

-- * ToADTArbitrary instances for per-constructor golden samples

instance ToADTArbitrary PolicyViolation
instance ToADTArbitrary (ClientMessage Tx)
instance ToADTArbitrary (TimedServerOutput Tx)
instance ToADTArbitrary InvalidInput
instance ToADTArbitrary HeadStatus
instance ToADTArbitrary FanoutProgressMode
instance ToADTArbitrary NetworkInfo
instance ToADTArbitrary (DecommitInvalidReason Tx)
instance ToADTArbitrary (ConfirmedSnapshot Tx)
instance ToADTArbitrary (PostChainTx Tx)
instance ToADTArbitrary (OnChainTx Tx)
instance ToADTArbitrary (PostTxError Tx)
instance ToADTArbitrary (ChainEvent Tx)
instance ToADTArbitrary (HeadState Tx)
instance ToADTArbitrary (SeenSnapshot Tx)
instance ToADTArbitrary (FanoutMode Tx)
instance ToADTArbitrary (NodeState Tx)
instance ToADTArbitrary SyncedStatus
instance ToADTArbitrary StallReason
instance ToADTArbitrary DepositStatus
instance ToADTArbitrary (Deposit Tx)
instance ToADTArbitrary Connectivity
instance ToADTArbitrary WhichEtcd
instance ToADTArbitrary (RequirementFailure Tx)
instance ToADTArbitrary (SideLoadRequirementFailure Tx)

-- * Test types for the generic codec

data GenericCBORSum
  = GenNullary
  | GenPositional Int Text
  | GenRecord {genA :: Word64, genB :: [Int], genC :: Maybe Text}
  deriving stock (Eq, Show, Generic)

instance ToCBOR GenericCBORSum where
  toCBOR = genericToCBOR

instance FromCBOR GenericCBORSum where
  fromCBOR = genericFromCBOR

newtype GenericCBORNewtype = GenericCBORNewtype Int
  deriving stock (Eq, Show, Generic)

instance ToCBOR GenericCBORNewtype where
  toCBOR = genericToCBOR

instance FromCBOR GenericCBORNewtype where
  fromCBOR = genericFromCBOR

spec :: Spec
spec = parallel $ do
  describe "genericToCBOR / genericFromCBOR" $ do
    it "encodes a nullary constructor as just its name tag" $
      serialize' GenNullary `shouldBe` serialize' ("GenNullary" :: Text)

    it "encodes the name tag followed by fields in declaration order" $
      serialize' (GenPositional 42 "hi")
        `shouldBe` toStrictByteString
          (toCBOR ("GenPositional" :: Text) <> toCBOR (42 :: Int) <> toCBOR ("hi" :: Text))

    it "encodes record fields in declaration order" $
      serialize' GenRecord{genA = 7, genB = [1, 2], genC = Just "x"}
        `shouldBe` toStrictByteString
          ( toCBOR ("GenRecord" :: Text)
              <> toCBOR (7 :: Word64)
              <> toCBOR ([1, 2] :: [Int])
              <> toCBOR (Just ("x" :: Text))
          )

    it "tags newtypes with their constructor name too" $
      serialize' (GenericCBORNewtype 7)
        `shouldBe` toStrictByteString (toCBOR ("GenericCBORNewtype" :: Text) <> toCBOR (7 :: Int))

    it "roundtrips all constructor shapes" $ do
      decodeFull' (serialize' GenNullary) `shouldBe` Right GenNullary
      decodeFull' (serialize' (GenPositional 42 "hi")) `shouldBe` Right (GenPositional 42 "hi")
      decodeFull' (serialize' GenRecord{genA = 7, genB = [1, 2], genC = Nothing})
        `shouldBe` Right GenRecord{genA = 7, genB = [1, 2], genC = Nothing}
      decodeFull' (serialize' (GenericCBORNewtype 7)) `shouldBe` Right (GenericCBORNewtype 7)

    it "fails decoding an unknown tag naming the type" $
      case decodeFull' @GenericCBORSum (serialize' ("Bogus" :: Text)) of
        Left err -> show err `shouldContain` "is not a proper CBOR-encoded GenericCBORSum"
        Right v -> expectationFailure $ "unexpectedly decoded: " <> show v

  describe "API types" $ do
    it "roundtrips Init rejection notifications including absent policies through the API envelope" $ do
      let participant = generateWith arbitrary 42
          fingerprint = generateWith arbitrary 43
      forM_ [Nothing, Just fingerprint] $ \ours ->
        forM_ [Nothing, Just fingerprint] $ \theirs -> do
          let message = ApiClientMessage (InitRejectedByPolicy ours [participant] [(participant, theirs)]) :: ApiMessage Tx
          decodeFull' (serialize' message) `shouldBe` Right message
          Aeson.eitherDecode (Aeson.encode message) `shouldBe` Right message

    it "roundtrips early recovery notifications through the API envelope" $ do
      let depositTxId = generateWith arbitrary 42
          deadline = generateWith arbitrary 43
          message = ApiClientMessage (RejectRecoverBeforeDeadline depositTxId deadline) :: ApiMessage Tx
      decodeFull' (serialize' message) `shouldBe` Right message
      Aeson.eitherDecode (Aeson.encode message) `shouldBe` Right message

    it "roundtrips deposit policy notifications through the API envelope" $ do
      let headId = generateWith arbitrary 42
          depositId = generateWith arbitrary 43
          message = ApiClientMessage (DepositRejectedByPolicy headId 7 depositId (MaxUTxOCountExceeded 5 4)) :: ApiMessage Tx
      decodeFull' (serialize' message) `shouldBe` Right message
      Aeson.eitherDecode (Aeson.encode message) `shouldBe` Right message

    it "roundtrips policy notifications through the API envelope" $ do
      let headId = generateWith arbitrary 42
          transactionId = generateWith arbitrary 43
          message = ApiClientMessage (TxPrunedByPolicy headId 7 transactionId (MaxUTxOCountExceeded 5 4)) :: ApiMessage Tx
      decodeFull' (serialize' message) `shouldBe` Right message
      Aeson.eitherDecode (Aeson.encode message) `shouldBe` Right message

    roundtripCBOR $ Proxy @(ClientInput Tx)
    roundtripCBOR $ Proxy @(ServerOutput Tx)
    roundtripCBOR $ Proxy @(TimedServerOutput Tx)
    roundtripCBOR $ Proxy @(ClientMessage Tx)
    roundtripCBOR $ Proxy @(Greetings Tx)
    roundtripCBOR $ Proxy @InvalidInput
    roundtripCBOR $ Proxy @(ApiMessage Tx)
    roundtripCBOR $ Proxy @HeadStatus
    roundtripCBOR $ Proxy @NetworkInfo
    roundtripCBOR $ Proxy @(DraftCommitTxRequest Tx)
    roundtripCBOR $ Proxy @(DraftCommitTxResponse Tx)
    roundtripCBOR $ Proxy @(SubmitTxRequest Tx)
    roundtripCBOR $ Proxy @TransactionSubmitted
    roundtripCBOR $ Proxy @(SideLoadSnapshotRequest Tx)
    roundtripCBOR $ Proxy @(SubmitL2TxRequest Tx)
    roundtripCBOR $ Proxy @SubmitL2TxResponse
    roundtripCBOR $ Proxy @OperationTimedOut

  -- 'Snapshot' gained 'depositTxId' between two released layouts. Its fields are
  -- a bare concatenation, so only the leading tag tells them apart and a node
  -- must keep decoding the older one to replay an event log written before the
  -- field existed.
  describe "Snapshot layouts" $ do
    let snapshot = generateWith (resize 5 arbitrary) 42 :: Snapshot Tx
        Snapshot{headId, version, number, confirmed, utxo, utxoToCommit, utxoToDecommit} = snapshot

    it "writes the current layout under a tag of its own" $
      serialize' snapshot `shouldSatisfy` BS.isPrefixOf (serialize' snapshotCBORTag)

    it "decodes the layout written before depositTxId existed" $ do
      let legacy =
            toStrictByteString $
              toCBOR snapshotCBORTagV1
                <> toCBOR headId
                <> toCBOR version
                <> toCBOR number
                <> toCBOR confirmed
                <> toCBOR utxo
                <> toCBOR utxoToCommit
                <> toCBOR utxoToDecommit
      decodeFull' legacy `shouldBe` Right snapshot{Snapshot.depositTxId = Nothing}

  describe "PartialFanoutState" $ do
    let progress =
          (generateWith (resize 3 arbitrary) 42 :: PartialFanoutState Tx)
            { distributedOutputs = mempty
            , readyToFanoutSent = False
            , unconfirmedSnapshot = Just $ generateWith (resize 3 arbitrary) 43
            }
    forM_ [("pending request", DatumClosed), ("observed progress", DatumFanoutProgress)] $ \(name, datum) ->
      it ("roundtrips " <> name <> " with no locally matching outputs and retained Closed context") $ do
        let fanoutState = progress{fanoutDatum = datum}
        decodeFull' (serialize' fanoutState) `shouldBe` Right fanoutState
        Aeson.fromJSON (toJSON fanoutState) `shouldBe` Aeson.Success fanoutState

  describe "Environment layouts" $ do
    let env = generateWith (resize 3 arbitrary) 42 :: Environment
        withoutPolicy tag =
          toCBOR (tag :: Text)
            <> toCBOR (party env)
            <> toCBOR (otherParties env)
            <> toCBOR (participants env)
            <> toCBOR (contestationPeriod env)
            <> toCBOR (depositPeriod env)
            <> toCBOR (depositActivation env)
            <> toCBOR (unsyncedPeriod env)
            <> toCBOR (configuredPeers env)

    it "writes the current layout under a tag of its own" $
      serialize' env `shouldSatisfy` BS.isPrefixOf (serialize' ("Environment2" :: Text))

    it "decodes the layout written before configuredPolicy existed" $
      decodeFull' (toStrictByteString $ withoutPolicy "Environment")
        `shouldBe` Right env{configuredPolicy = Nothing}

    it "does not consume the field following a legacy environment" $ do
      let bytes = toStrictByteString $ toCBOR ("LegacyWrapper" :: Text) <> withoutPolicy "Environment" <> toCBOR (42 :: Int)
      decodeFull' bytes `shouldBe` Right (LegacyWrapper env{configuredPolicy = Nothing} 42)

    it "rejects a current layout with a missing policy field" $
      decodeFull' @Environment (toStrictByteString $ withoutPolicy "Environment2")
        `shouldSatisfy` isLeft

    it "decodes JSON without a configured policy" $
      Aeson.fromJSON (withoutField "configuredPolicy" $ toJSON env)
        `shouldBe` Aeson.Success env{configuredPolicy = Nothing}

    forM_ [Nothing, Just (generateWith arbitrary 42)] $ \policy ->
      it ("roundtrips a configured policy of " <> show policy) $ do
        let configured = env{configuredPolicy = policy}
        decodeFull' (serialize' configured) `shouldBe` Right configured
        Aeson.fromJSON (toJSON configured) `shouldBe` Aeson.Success configured

  describe "policy binding persistence" $ do
    forM_ (zip ["NodeInSync", "NodeCatchingUp"] $ generateWith (genGoldenSamples @(NodeState Tx)) 42) $ \(tag, sample) -> do
      let unbound = sample{headPolicies = Nothing}
          oldEncoding = toCBOR (tag :: Text) <> toCBOR (headState sample) <> toCBOR (deposits sample) <> toCBOR (chainPointTime sample)
      it ("loads pre-policy CBOR as unbound: " <> toString tag) $
        decodeFull' (toStrictByteString oldEncoding) `shouldBe` Right unbound
      it ("leaves the following CBOR field intact: " <> toString tag) $
        decodeFull' (toStrictByteString $ toCBOR ("LegacyWrapper" :: Text) <> oldEncoding <> toCBOR (42 :: Int))
          `shouldBe` Right (LegacyWrapper unbound 42)
      it ("loads JSON without a policy binding: " <> toString tag) $
        Aeson.fromJSON (withoutField "headPolicies" $ toJSON sample) `shouldBe` Aeson.Success unbound
      it ("rejects a truncated policy layout: " <> toString tag) $
        decodeFull' @(NodeState Tx) (toStrictByteString $ toCBOR (tag <> "Policy") <> toCBOR (headState sample) <> toCBOR (deposits sample) <> toCBOR (chainPointTime sample))
          `shouldSatisfy` isLeft

  describe "pre-policy API fixtures" $ do
    legacyCBOR (Proxy @Environment) "golden/legacy-policy/Environment.cbor"
    legacyCBOR (Proxy @(Greetings Tx)) "golden/legacy-policy/Greetings.cbor"
    legacyCBOR (Proxy @(NodeState Tx)) "golden/legacy-policy/NodeState.cbor"
    legacyCBOR (Proxy @(ServerOutput Tx)) "golden/legacy-policy/ServerOutput.cbor"
    legacyCBOR (Proxy @(StateEvent Tx)) "golden/legacy-policy/StateEvent.cbor"

  describe "protocol types" $ do
    roundtripCBOR $ Proxy @(Snapshot Tx)
    roundtripCBOR $ Proxy @(ConfirmedSnapshot Tx)
    roundtripCBOR $ Proxy @(PostChainTx Tx)
    roundtripCBOR $ Proxy @(OnChainTx Tx)
    roundtripCBOR $ Proxy @(PostTxError Tx)
    roundtripCBOR $ Proxy @(ChainEvent Tx)
    roundtripCBOR $ Proxy @ChainStateAt
    roundtripCBOR $ Proxy @(HeadState Tx)
    roundtripCBOR $ Proxy @(SeenSnapshot Tx)
    roundtripCBOR $ Proxy @(NodeState Tx)
    roundtripCBOR $ Proxy @(Deposit Tx)
    roundtripCBOR $ Proxy @(TrackedDeposit Tx)
    roundtripCBOR $ Proxy @Environment
    roundtripCBOR $ Proxy @Connectivity
    roundtripCBOR $ Proxy @HeadId
    roundtripCBOR $ Proxy @HeadSeed
    roundtripCBOR $ Proxy @OnChainId
    roundtripCBOR $ Proxy @Party
    roundtripCBOR $ Proxy @HeadParameters
    roundtripCBOR $ Proxy @ContestationPeriod
    roundtripCBOR $ Proxy @DepositPeriod
    roundtripCBOR $ Proxy @SnapshotNumber
    roundtripCBOR $ Proxy @SnapshotVersion
    roundtripCBOR $ Proxy @ChainSlot
    roundtripCBOR $ Proxy @(Signature (Snapshot Tx))
    roundtripCBOR $ Proxy @(MultiSignature (Snapshot Tx))
    roundtripCBOR $ Proxy @(Signed (Message Tx))
    roundtripCBOR $ Proxy @NodeId
    roundtripCBOR $ Proxy @ProtocolVersion
    roundtripCBOR $ Proxy @Host
    roundtripCBOR $ Proxy @PolicyViolation
    roundtripCBOR $ Proxy @ValidationError
    roundtripCBOR $ Proxy @ApiTransactionTimeout
    roundtripCBOR $ Proxy @UnsyncedPeriod
    roundtripCBOR $ Proxy @ChainPointTime
    roundtripCBOR $ Proxy @SimpleTx
    roundtripCBOR $ Proxy @SimpleChainState
    roundtripCBOR $ Proxy @NetworkId
    roundtripCBOR $ Proxy @NetworkMagic
    roundtripCBOR $ Proxy @ChainPoint

  describe "persisted types" $ do
    goldenCBOR "HeadPolicyBound Tx" "golden/HeadPolicyBound.cbor" ((: []) <$> (HeadPolicyBound <$> arbitrary <*> arbitrary :: Gen (StateChanged Tx)))
    roundtripCBOR $ Proxy @(StateChanged Tx)
    roundtripCBOR $ Proxy @(StateEvent Tx)
    -- Locks the on-disk format of hydra.db events: one sample per
    -- 'StateChanged' constructor, stored as raw CBOR.
    goldenCBOR "StateEvent Tx" "golden/StateEvent.cbor" genGoldenStateEvents

  -- One golden per CBOR-encoded type, one sample per constructor. Locks the
  -- byte-level formats of the hydra.db event payloads and the API/network
  -- wire messages.
  describe "golden formats" $ do
    goldenCBOR "ClientInput Tx" "golden/ClientInput.cbor" (genGoldenSamples @(ClientInput Tx))
    goldenCBOR "ServerOutput Tx" "golden/ServerOutput.cbor" (genGoldenSamples @(ServerOutput Tx))
    goldenCBOR "TimedServerOutput Tx" "golden/TimedServerOutput.cbor" (genGoldenSamples @(TimedServerOutput Tx))
    goldenCBOR "ClientMessage Tx" "golden/ClientMessage.cbor" (genGoldenSamples @(ClientMessage Tx))
    goldenCBOR "Greetings Tx" "golden/Greetings.cbor" (genGoldenSamples @(Greetings Tx))
    goldenCBOR "InvalidInput" "golden/InvalidInput.cbor" (genGoldenSamples @InvalidInput)
    goldenCBOR "HeadStatus" "golden/HeadStatus.cbor" (genGoldenSamples @HeadStatus)
    goldenCBOR "FanoutProgressMode" "golden/FanoutProgressMode.cbor" (genGoldenSamples @FanoutProgressMode)
    goldenCBOR "NetworkInfo" "golden/NetworkInfo.cbor" (genGoldenSamples @NetworkInfo)
    goldenCBOR "DecommitInvalidReason Tx" "golden/DecommitInvalidReason.cbor" (genGoldenSamples @(DecommitInvalidReason Tx))
    goldenCBOR "Message Tx" "golden/Message.cbor" (genGoldenSamples @(Message Tx))
    goldenCBOR "ConfirmedSnapshot Tx" "golden/ConfirmedSnapshot.cbor" (genGoldenSamples @(ConfirmedSnapshot Tx))
    goldenCBOR "PostChainTx Tx" "golden/PostChainTx.cbor" (genGoldenSamples @(PostChainTx Tx))
    -- OnDepositTx includes payment key hashes. Older chain observations
    -- without this field cannot be decoded. The event store uses StateEvent.
    goldenCBOR "OnChainTx Tx" "golden/OnChainTx.cbor" (genGoldenSamples @(OnChainTx Tx))
    goldenCBOR "PostTxError Tx" "golden/PostTxError.cbor" (genGoldenSamples @(PostTxError Tx))
    goldenCBOR "ChainEvent Tx" "golden/ChainEvent.cbor" (genGoldenSamples @(ChainEvent Tx))
    goldenCBOR "HeadState Tx" "golden/HeadState.cbor" (genGoldenSamples @(HeadState Tx))
    -- Pin the terminal tag separately.
    goldenCBOR "Finalized HeadState Tx" "golden/FinalizedHeadState.cbor" (map Finalized <$> genGoldenSample @(FinalizedState Tx))
    goldenCBOR "SeenSnapshot Tx" "golden/SeenSnapshot.cbor" (genGoldenSamples @(SeenSnapshot Tx))
    goldenCBOR "FanoutMode Tx" "golden/FanoutMode.cbor" (genGoldenSamples @(FanoutMode Tx))
    goldenCBOR "NodeState Tx" "golden/NodeState.cbor" (genGoldenSamples @(NodeState Tx))
    goldenCBOR "SyncedStatus" "golden/SyncedStatus.cbor" (genGoldenSamples @SyncedStatus)
    goldenCBOR "StallReason" "golden/StallReason.cbor" (genGoldenSamples @StallReason)
    goldenCBOR "DepositStatus" "golden/DepositStatus.cbor" (genGoldenSamples @DepositStatus)
    goldenCBOR "Deposit Tx" "golden/Deposit.cbor" (genGoldenSamples @(Deposit Tx))
    goldenCBOR "Connectivity" "golden/Connectivity.cbor" (genGoldenSamples @Connectivity)
    goldenCBOR "WhichEtcd" "golden/WhichEtcd.cbor" (genGoldenSamples @WhichEtcd)
    goldenCBOR "RequirementFailure Tx" "golden/RequirementFailure.cbor" (genGoldenSamples @(RequirementFailure Tx))
    goldenCBOR "SideLoadRequirementFailure Tx" "golden/SideLoadRequirementFailure.cbor" (genGoldenSamples @(SideLoadRequirementFailure Tx))
    -- Single-constructor domain types (tagged newtypes and records), sampled
    -- through their own 'Arbitrary' instances.
    goldenCBOR "HeadId" "golden/HeadId.cbor" (genGoldenSample @HeadId)
    goldenCBOR "HeadSeed" "golden/HeadSeed.cbor" (genGoldenSample @HeadSeed)
    goldenCBOR "OnChainId" "golden/OnChainId.cbor" (genGoldenSample @OnChainId)
    goldenCBOR "Party" "golden/Party.cbor" (genGoldenSample @Party)
    goldenCBOR "HeadParameters" "golden/HeadParameters.cbor" (genGoldenSample @HeadParameters)
    goldenCBOR "ContestationPeriod" "golden/ContestationPeriod.cbor" (genGoldenSample @ContestationPeriod)
    goldenCBOR "DepositPeriod" "golden/DepositPeriod.cbor" (genGoldenSample @DepositPeriod)
    goldenCBOR "SnapshotNumber" "golden/SnapshotNumber.cbor" (genGoldenSample @SnapshotNumber)
    goldenCBOR "SnapshotVersion" "golden/SnapshotVersion.cbor" (genGoldenSample @SnapshotVersion)
    goldenCBOR "ChainSlot" "golden/ChainSlot.cbor" (genGoldenSample @ChainSlot)
    goldenCBOR "Signature (Snapshot Tx)" "golden/Signature.cbor" (genGoldenSample @(Signature (Snapshot Tx)))
    goldenCBOR "MultiSignature (Snapshot Tx)" "golden/MultiSignature.cbor" (genGoldenSample @(MultiSignature (Snapshot Tx)))
    goldenCBOR "Snapshot Tx" "golden/Snapshot.cbor" (genGoldenSample @(Snapshot Tx))
    goldenCBOR "Signed (Message Tx)" "golden/Signed.cbor" (genGoldenSample @(Signed (Message Tx)))
    goldenCBOR "NodeId" "golden/NodeId.cbor" (genGoldenSample @NodeId)
    goldenCBOR "ProtocolVersion" "golden/ProtocolVersion.cbor" (genGoldenSample @ProtocolVersion)
    goldenCBOR "Host" "golden/Host.cbor" (genGoldenSample @Host)
    goldenCBOR "ValidationError" "golden/ValidationError.cbor" (genGoldenSample @ValidationError)
    goldenCBOR "PolicyValidationError" "golden/PolicyValidationError.cbor" (map PolicyValidationError <$> genGoldenSamples @PolicyViolation)
    goldenCBOR "SnapshotRequestRejectedByPolicy" "golden/SnapshotRequestRejectedByPolicy.cbor" $ do
      headId <- arbitrary
      transactionId <- arbitrary
      depositId <- arbitrary
      pure
        [ SnapshotRequestRejectedByPolicy headId 1 tx deposit (MaxUTxOCountExceeded 2 1) :: ClientMessage Tx
        | tx <- [Nothing, Just transactionId]
        , deposit <- [Nothing, Just depositId]
        ]
    goldenCBOR "PolicyAssetsViolation" "golden/PolicyAssetsViolation.cbor" $
      filter (\case PolicyAssetsViolation{} -> True; _ -> False) <$> genGoldenSamples @PolicyViolation
    goldenCBOR "InitRejectedByPolicy" "golden/InitRejectedByPolicy.cbor" $ do
      participant <- arbitrary
      fingerprint <- arbitrary
      pure [InitRejectedByPolicy ours [participant] [(participant, theirs)] :: ClientMessage Tx | ours <- [Nothing, Just fingerprint], theirs <- [Nothing, Just fingerprint]]
    goldenCBOR "DepositRejectedByPolicy" "golden/DepositRejectedByPolicy.cbor" $ do
      headId <- arbitrary
      depositId <- arbitrary
      pure [DepositRejectedByPolicy headId 7 depositId (MaxUTxOCountExceeded 5 4) :: ClientMessage Tx]
    goldenCBOR "TxPrunedByPolicy" "golden/TxPrunedByPolicy.cbor" $ do
      headId <- arbitrary
      transactionId <- arbitrary
      pure [TxPrunedByPolicy headId 7 transactionId (MaxUTxOCountExceeded 5 4) :: ClientMessage Tx]
    goldenCBOR "SubmitTxPolicyInvalid" "golden/SubmitTxPolicyInvalid.cbor" $
      pure [SubmitTxPolicyInvalidResponse $ MaxUTxOCountExceeded 2 1]
    goldenCBOR "ApiTransactionTimeout" "golden/ApiTransactionTimeout.cbor" (genGoldenSample @ApiTransactionTimeout)
    goldenCBOR "UnsyncedPeriod" "golden/UnsyncedPeriod.cbor" (genGoldenSample @UnsyncedPeriod)
    goldenCBOR "ChainPointTime" "golden/ChainPointTime.cbor" (genGoldenSample @ChainPointTime)
    goldenCBOR "ChainStateAt" "golden/ChainStateAt.cbor" (genGoldenSample @ChainStateAt)
    goldenCBOR "Environment" "golden/Environment.cbor" (genGoldenSample @Environment)
    goldenCBOR "NetworkMagic" "golden/NetworkMagic.cbor" (genGoldenSample @NetworkMagic)
    -- Multi-constructor orphans from hydra-cardano-api, enumerated explicitly
    -- ('ToADTArbitrary' needs field-wise 'Arbitrary' instances these types
    -- do not have).
    goldenCBOR "NetworkId" "golden/NetworkId.cbor" genGoldenNetworkIds
    goldenCBOR "ChainPoint" "golden/ChainPoint.cbor" genGoldenChainPoints

-- | One sample per 'NetworkId' constructor.
genGoldenNetworkIds :: Gen [NetworkId]
genGoldenNetworkIds = do
  magic <- arbitrary
  pure [Hydra.Cardano.Api.Mainnet, Testnet magic]

-- | One sample per 'ChainPoint' constructor.
genGoldenChainPoints :: Gen [ChainPoint]
genGoldenChainPoints = do
  point <- arbitrary `suchThat` (/= ChainPointAtGenesis)
  pure [ChainPointAtGenesis, point]

-- | One 'StateEvent' per 'StateChanged' constructor, in declaration order:
-- 'ToADTArbitrary' enumerates the constructors generically, so coverage of
-- every constructor holds by construction and new constructors are included
-- automatically. Samples are generated small (resized): the golden file
-- locks tags and field order, which small values exercise just as well.
genGoldenStateEvents :: Gen [StateEvent Tx]
genGoldenStateEvents = do
  ADTArbitrary{adtCAPs} <- resize 5 $ toADTArbitrary (Proxy @(StateChanged Tx))
  forM (zip [0 ..] adtCAPs) $ \(i, ConstructorArbitraryPair{capArbitrary}) ->
    StateEvent i capArbitrary <$> arbitrary

-- | A trailing field detects legacy decoders consuming bytes from their parent.
data LegacyWrapper a = LegacyWrapper a Int
  deriving stock (Eq, Show, Generic)

instance FromCBOR a => FromCBOR (LegacyWrapper a) where
  fromCBOR = genericFromCBOR

withoutField :: Aeson.Key -> Aeson.Value -> Aeson.Value
withoutField key = \case
  Aeson.Object fields -> Aeson.Object $ KeyMap.delete key fields
  value -> value

-- | Old fixtures must decode, but re-encoding uses the new versioned layouts.
legacyCBOR :: forall a. (FromCBOR a, Show a) => Proxy a -> FilePath -> Spec
legacyCBOR _ path =
  it ("decodes " <> path) $ do
    bytes <- readFileBS path
    decodeFull' @[a] bytes `shouldSatisfy` isRight
