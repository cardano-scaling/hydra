module Hydra.Tx.Init where

import Hydra.Cardano.Api

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Hydra.Prelude hiding (toList)

import Data.ByteString qualified as BS
import GHC.IsList (toList)
import Hydra.Contract.Head qualified as Head
import Hydra.Contract.HeadState qualified as Head
import Hydra.Contract.HeadTokens qualified as HeadTokens
import Hydra.Contract.MintAction (MintAction (..))
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.ContestationPeriod qualified as ContestationPeriod
import Hydra.Tx.DepositPeriod qualified as DepositPeriod
import Hydra.Tx.HeadId (HeadId, HeadSeed, mkHeadId, txInToHeadSeed)
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.OnChainId (OnChainId (..))
import Hydra.Tx.Party (partyFromChain, partyToChain)
import Hydra.Tx.Utils (assetNameToOnChainId, findFirst, hydraHeadV2AssetName, mkHydraHeadV2TxName, onChainIdToAssetName)
import PlutusLedgerApi.Common (FromData, toBuiltin)
import PlutusLedgerApi.V3 (POSIXTime (..), PubKeyHash (..))

-- * Construction

-- | Create the init transaction from some 'HeadParameters' and a single TxIn
-- which will be used as unique parameter for minting NFTs.
initTx ::
  forall era.
  (Exp.IsEra era, IsBabbageBasedEra era) =>
  NetworkId ->
  -- | Current protocol parameters, used to compute worst-case min-UTxO.
  PParams (ShelleyLedgerEra era) ->
  -- | Seed input.
  TxIn ->
  -- | Verification key hashes of all participants.
  [OnChainId] ->
  HeadParameters ->
  Api.Tx era
initTx networkId pparams seedTxIn participants parameters =
  Exp.obtainCommonConstraints (Exp.useEra @era) $
    Builder.buildPartialTransaction $
      initTxBody networkId pparams seedTxIn participants parameters

-- | Build the Init body in the L1 era. The accumulator still commits to
-- Conway outputs inside the Head.
initTxBody ::
  (Exp.IsEra era, IsBabbageBasedEra era) =>
  NetworkId ->
  PParams (ShelleyLedgerEra era) ->
  TxIn ->
  [OnChainId] ->
  HeadParameters ->
  Exp.TxBodyContent (ShelleyLedgerEra era)
initTxBody networkId pparams seedTxIn participants parameters =
  Exp.defaultTxBodyContent
    & Builder.addKeyInputs [seedTxIn]
    & Builder.addOutputs [openHeadOutput]
    & Builder.mintAssets (HeadTokens.mkHeadTokenScript seedTxIn) Mint (fromList $ (hydraHeadV2AssetName, 1) : participationTokens)
    & Exp.setTxMetadata (mkHydraHeadV2TxName "InitTx")
 where
  participationTokens =
    [(onChainIdToAssetName oid, 1) | oid <- participants]

  -- Set head output ADA to cover the worst-case min-UTxO: a ClosedDatum with
  -- N contesters (all parties contest, the maximum the datum can grow to).
  -- This ensures the wallet never needs to bump the head value at Close or
  -- Contest time, which would violate the strict equality check on-chain.
  openHeadOutput =
    modifyTxOutValue (worstCaseMinLovelace <>) $
      mkHeadOutput networkId tokenPolicyId participants openHeadDatum

  worstCaseMinLovelace =
    minUTxOValue pparams $
      mkHeadOutput networkId tokenPolicyId participants worstCaseClosedDatum

  worstCaseClosedDatum =
    mkTxOutDatumInline $
      Head.Closed
        Head.ClosedDatum
          { headId = toPlutusCurrencySymbol tokenPolicyId
          , parties = map partyToChain parties
          , contestationPeriod = ContestationPeriod.toChain contestationPeriod
          , depositPeriod = DepositPeriod.toChain depositPeriod
          , version = toInteger (maxBound @Word64)
          , snapshotNumber = toInteger (maxBound @Word64)
          , contesters = replicate (length participants) (PubKeyHash $ toBuiltin $ BS.replicate 28 0)
          , contestationDeadline = POSIXTime (toInteger (maxBound @Word64))
          , accumulatorCommitment =
              Accumulator.getAccumulatorCommitment $
                Accumulator.buildFromUTxO @Tx mempty
          , headAdaOverhead = toInteger (maxBound @Word64)
          }

  tokenPolicyId = HeadTokens.headPolicyId seedTxIn

  openHeadDatum =
    mkTxOutDatumInline $
      Head.Open
        Head.OpenDatum
          { headSeed = toPlutusTxOutRef seedTxIn
          , headId = toPlutusCurrencySymbol tokenPolicyId
          , parties = map partyToChain parties
          , contestationPeriod = ContestationPeriod.toChain contestationPeriod
          , depositPeriod = DepositPeriod.toChain depositPeriod
          , version = 0
          , accumulatorHash = toBuiltin $ Accumulator.getAccumulatorHash $ Accumulator.buildFromUTxO @Tx mempty
          , headAdaOverhead = let Coin n = selectLovelace worstCaseMinLovelace in n
          }

  HeadParameters{contestationPeriod, depositPeriod, parties} = parameters

mkHeadOutput :: forall ctx era. IsMaryBasedEra era => NetworkId -> PolicyId -> [OnChainId] -> Api.TxOutDatum ctx era -> Api.TxOut ctx era
mkHeadOutput networkId tokenPolicyId participants datum =
  Api.TxOut
    (mkScriptAddress networkId Head.validatorScript)
    (mkTxOutValue $ fromList $ st : pts)
    datum
    Api.ReferenceScriptNone
 where
  st = (AssetId tokenPolicyId hydraHeadV2AssetName, 1)

  pts =
    [ (AssetId tokenPolicyId an, 1)
    | oid <- participants
    , let an = onChainIdToAssetName oid
    ]

-- * Observation

-- | Data which can be observed from an `initTx`.
data InitObservation = InitObservation
  { headId :: HeadId
  , headSeed :: HeadSeed
  , headParameters :: HeadParameters
  , participants :: [OnChainId]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data NotAnInitReason
  = NoHeadOutput
  | NotAHeadDatum
  | InvalidInitialVersion
  | InvalidInitialAccumulator
  | InvalidInitialHeadValue
  | InvalidPartyInDatum
  | InvalidContestationPeriodInDatum Text
  | InvalidDepositPeriodInDatum Text
  | NoSTFound
  | NotAHeadPolicy
  | NoTokensMinted
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

-- | Whether the reason describes a transaction that really did mint this head's
-- tokens but carries a datum the node cannot use, as opposed to a transaction
-- that is simply not an init. Only the former is worth reporting: the latter
-- fires for every unrelated transaction on the chain, and for every
-- increment/decrement.
isMalformedInit :: NotAnInitReason -> Bool
isMalformedInit = \case
  InvalidInitialVersion -> True
  InvalidInitialAccumulator -> True
  InvalidInitialHeadValue -> True
  InvalidPartyInDatum -> True
  InvalidContestationPeriodInDatum{} -> True
  InvalidDepositPeriodInDatum{} -> True
  NoHeadOutput -> False
  NotAHeadDatum -> False
  NoSTFound -> False
  NotAHeadPolicy -> False
  NoTokensMinted -> False

-- | Identify a init tx by checking the output value for holding tokens that are
-- valid head tokens (checked by seed + policy).
observeInitTx ::
  Tx ->
  Either NotAnInitReason InitObservation
observeInitTx tx = do
  (headOut, headState) <-
    findFirst matchHeadOutput (txOuts' tx) ?> NoHeadOutput

  -- check that we have a proper head
  (pid, datum, seedTxIn) <- case headState of
    Head.Open datum@Head.OpenDatum{headSeed, headId} -> do
      pid <- fromPlutusCurrencySymbol headId ?> NotAHeadPolicy
      seedTxIn <- fromPlutusTxOutRef headSeed ?> NotAHeadDatum
      pure (pid, datum, seedTxIn)
    _ -> Left NotAHeadDatum

  -- Check minted value to distinguish from increment/decrement
  let mintedValue = txMintedValue tx
      stAssetId = AssetId pid hydraHeadV2AssetName
  unless (selectAsset mintedValue stAssetId == 1) $
    Left NoTokensMinted

  -- check that ST is present in the head output
  unless (selectAsset (txOutValue headOut) stAssetId == 1) $
    Left NoSTFound

  -- check that we are using the same seed and headId matches
  unless (pid == HeadTokens.headPolicyId seedTxIn) $
    Left NotAHeadPolicy

  -- NOTE: From here on the transaction really did mint this head's tokens, so a
  -- failure means a malformed init rather than "not an init" (cf.
  -- 'isMalformedInit'). The minting policy constrains none of these datum
  -- fields, in particular neither period is checked for sign on-chain.
  let Head.OpenDatum{parties = onChainParties, contestationPeriod = onChainContestationPeriod, depositPeriod = onChainDepositPeriod, version, accumulatorHash, headAdaOverhead} = datum
      initialAccumulator = toBuiltin $ Accumulator.getAccumulatorHash $ Accumulator.buildFromUTxO @Tx mempty
      headTokens = fromList [(asset, q) | (asset@(AssetId policy _), q) <- toList mintedValue, policy == pid]
  unless (version == 0) $ Left InvalidInitialVersion
  unless (accumulatorHash == initialAccumulator) $ Left InvalidInitialAccumulator
  -- The initial snapshot is empty. Only the minted Head tokens and the datum's
  -- ADA overhead belong in its output; Close preserves both version and overhead.
  unless (txOutValue headOut == headTokens <> lovelaceToValue (Coin headAdaOverhead)) $
    Left InvalidInitialHeadValue

  parties <-
    traverse partyFromChain onChainParties ?> InvalidPartyInDatum

  contestationPeriod <-
    first InvalidContestationPeriodInDatum $ ContestationPeriod.fromChain onChainContestationPeriod

  depositPeriod <-
    first InvalidDepositPeriodInDatum $ DepositPeriod.fromChain onChainDepositPeriod

  pure $
    InitObservation
      { headId = mkHeadId pid
      , headSeed = txInToHeadSeed seedTxIn
      , headParameters = HeadParameters{contestationPeriod, depositPeriod, parties}
      , participants = assetNameToOnChainId <$> mintedTokenNames pid
      }
 where
  matchHeadOutput :: FromData a => TxOut CtxTx -> Maybe (TxOut CtxTx, a)
  matchHeadOutput out = do
    guard $ isScriptTxOut Head.validatorScript out
    (out,) <$> (fromScriptData =<< txOutScriptData out)

  mintedTokenNames pid =
    [ assetName
    | (AssetId policyId assetName, q) <- toList $ txMintedValue tx
    , q == 1 -- NOTE: Only consider unique tokens
    , policyId == pid
    , assetName /= hydraHeadV2AssetName
    ]
