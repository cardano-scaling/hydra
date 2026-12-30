module Hydra.Tx.Utils where

import Hydra.Cardano.Api
import Hydra.Prelude hiding (toList)

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api (AlonzoTxAuxData (..), auxDataHashTxBodyL, auxDataTxL, bodyTxL, hashTxAuxData)
import Cardano.Ledger.Core (TxLevel (..))
import Cardano.Ledger.Core qualified as LedgerCore
import Control.Lens ((.~), (^.))
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe.Strict (StrictMaybe (..))
import GHC.IsList (IsList (..))
import Hydra.Contract.Util (hydraHeadV2)
import Hydra.Tx.HeadId (HeadId, mkHeadId)
import Hydra.Tx.OnChainId (OnChainId (..))
import PlutusLedgerApi.V3 (fromBuiltin, getPubKeyHash)

hydraHeadV2AssetName :: AssetName
hydraHeadV2AssetName = unsafeAssetName (fromBuiltin hydraHeadV2)

-- | The metadata label used for identifying Hydra protocol transactions. As
-- suggested by a friendly large language model: The number most commonly
-- associated with "Hydra" is 5, as in the mythological creature Hydra, which
-- had multiple heads, and the number 5 often symbolizes multiplicity or
-- diversity. However, there is no specific numerical association for Hydra
-- smaller than 10000 beyond this mythological reference.
hydraMetadataLabel :: Word64
hydraMetadataLabel = 55555

-- | Create a transaction metadata entry to identify Hydra transactions (for
-- informational purposes).
mkHydraHeadV2TxName :: Text -> TxMetadata
mkHydraHeadV2TxName name =
  TxMetadata $ Map.fromList [(hydraMetadataLabel, TxMetaText $ "HydraV2/" <> name)]

assetNameToOnChainId :: AssetName -> OnChainId
assetNameToOnChainId = UnsafeOnChainId . serialiseToRawBytes

onChainIdToAssetName :: OnChainId -> AssetName
onChainIdToAssetName = unsafeAssetName . serialiseToRawBytes

-- | Find first occurrence including a transformation.
findFirst :: Foldable t => (a -> Maybe b) -> t a -> Maybe b
findFirst fn = getFirst . foldMap (First . fn)

-- | Derive the 'OnChainId' from a Cardano 'PaymentKey'. The on-chain identifier
-- is the public key hash as it is also available to plutus validators.
verificationKeyToOnChainId :: VerificationKey PaymentKey -> OnChainId
verificationKeyToOnChainId =
  UnsafeOnChainId . fromBuiltin . getPubKeyHash . toPlutusKeyHash . verificationKeyHash

headTokensFromValue :: PlutusScript -> Value -> PolicyAssets
headTokensFromValue headTokenScript v =
  fromList $
    [ (assetName, q)
    | (AssetId pid assetName, q) <- toList v
    , pid == scriptPolicyId (PlutusScript headTokenScript)
    ]

addMetadata :: TxMetadata -> Tx -> LedgerCore.Tx TopTx LedgerEra -> LedgerCore.Tx TopTx LedgerEra
addMetadata (TxMetadata newMetadata) blueprintTx tx =
  let
    newMetadataMap = toShelleyMetadata newMetadata
    newAuxData =
      case toLedgerTx blueprintTx ^. auxDataTxL of
        SNothing -> AlonzoTxAuxData newMetadataMap mempty mempty
        SJust (AlonzoTxAuxData metadata timeLocks languageMap) ->
          AlonzoTxAuxData (Map.union metadata newMetadataMap) timeLocks languageMap
   in
    tx
      & auxDataTxL .~ SJust newAuxData
      & bodyTxL . auxDataHashTxBodyL .~ SJust (hashTxAuxData newAuxData)

-- | Type to encapsulate one of the two possible incremental actions or a
-- regular snapshot. This actually signals that our snapshot modeling is likely
-- not ideal but for now we want to keep track of both fields (de/commit) since
-- we might want to support batch de/commits too in the future, but having both fields
-- be Maybe UTxO introduces a lot of checks if the value is Nothing or mempty.
--
-- TODO: Remove this type. Since GHSA-f825-9gwc-h5xq, 'Hydra.Tx.Close.closeTx'
-- no longer distinguishes 'ToCommit' from 'ToDecommit' (which accumulator to
-- store is decided by comparing the snapshot version with the open version),
-- so the only remaining uses are picking 'CloseAny' when nothing is pending
-- and rejecting a snapshot with both a commit and a decommit. Both can be
-- expressed directly on the snapshot's 'utxoToCommit' / 'utxoToDecommit'.
data IncrementalAction = ToCommit | ToDecommit | NoThing deriving stock (Eq, Show)

setIncrementalActionMaybe :: Maybe UTxO -> Maybe UTxO -> Maybe IncrementalAction
setIncrementalActionMaybe utxoToCommit utxoToDecommit =
  case (utxoToCommit, utxoToDecommit) of
    (Just _, Just _) -> Nothing
    (Just _, Nothing) -> Just ToCommit
    (Nothing, Just _) -> Just ToDecommit
    (Nothing, Nothing) -> Just NoThing

-- | Find (if it exists) the head identifier contained in given `TxOut`.
findStateToken :: Api.TxOut ctx era -> Maybe HeadId
findStateToken =
  fmap (mkHeadId . fst) . findHeadAssetId

findHeadAssetId :: Api.TxOut ctx era -> Maybe (PolicyId, AssetName)
findHeadAssetId (Api.TxOut _ value _ _) =
  flip findFirst (toList $ txOutValueToValue value) $ \case
    (AssetId pid aname, q)
      | aname == hydraHeadV2AssetName && q == 1 ->
          Just (pid, aname)
    _ ->
      Nothing

-- | Only the payout range belongs to the Head. Keep its original L1 references
-- and ignore any change the wallet added after it.
observePayouts :: Exp.IsEra era => Api.Tx era -> Word16 -> Integer -> Maybe UTxO
observePayouts tx offset count = do
  let payouts = List.genericTake count $ List.genericDrop offset $ txOuts' tx
  outputs <- traverse (toHeadOutput . toCtxUTxOTxOut) payouts
  pure $ UTxO.fromList $ zip (mkTxIn tx <$> [offset ..]) outputs

-- | Keep the original datum and reference script. A script that Conway cannot
-- represent makes the whole payout unobservable.
toHeadOutput :: forall era. Exp.IsEra era => Api.TxOut CtxUTxO era -> Maybe (TxOut CtxUTxO)
toHeadOutput out = case Exp.useEra @era of
  Exp.ConwayEra -> Just out
  Exp.DijkstraEra -> do
    let Api.TxOut address value datum ref = out
    script <- case ref of
      Api.ReferenceScriptNone -> pure ReferenceScriptNone
      Api.ReferenceScript _ s -> ReferenceScript s <$ toScriptInEra ShelleyBasedEraConway s
    let headDatum = case datum of
          Api.TxOutDatumNone -> TxOutDatumNone
          Api.TxOutDatumHash _ h -> TxOutDatumHash h
          Api.TxOutDatumInline _ d -> TxOutDatumInline d
    pure $ TxOut (fromShelleyAddr ShelleyBasedEraConway $ toShelleyAddr address) (txOutValueToValue value) headDatum script
