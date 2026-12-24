module Hydra.Tx.Decrement where

import Hydra.Cardano.Api

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Data.Set qualified as Set
import Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import Hydra.Contract.Head qualified as Head
import Hydra.Contract.HeadState qualified as Head
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.ContestationPeriod qualified as ContestationPeriod
import Hydra.Tx.Crypto (MultiSignature (..), observedSignatures, toPlutusSignatures)
import Hydra.Tx.DepositPeriod qualified as DepositPeriod
import Hydra.Tx.HeadId (HeadId)
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.Party (partyToChain)
import Hydra.Tx.ScriptRegistry (ScriptRegistry, headReference)
import Hydra.Tx.Snapshot (Snapshot (..), SnapshotNumber, SnapshotVersion, fromChainSnapshotNumber, fromChainSnapshotVersion)
import Hydra.Tx.Snapshot qualified as Snapshot
import Hydra.Tx.Utils (findStateToken, mkHydraHeadV2TxName)
import PlutusLedgerApi.V3 (toBuiltin)

-- * Construction

-- | Construct a _decrement_ transaction which takes as input some 'UTxO' present
-- in the L2 ledger state and makes it available on L1.
decrementTx ::
  (Exp.IsEra era, IsBabbageBasedEra era) =>
  -- | Published Hydra scripts to reference.
  ScriptRegistry ->
  -- | Party who's authorizing this transaction
  VerificationKey PaymentKey ->
  -- | Head seed and identifier
  (TxIn, PolicyId) ->
  -- | Parameters of the head.
  HeadParameters ->
  -- | Everything needed to spend the Head state-machine output.
  (TxIn, Api.TxOut CtxUTxO era) ->
  -- | Confirmed Snapshot
  Snapshot Tx ->
  MultiSignature (Snapshot Tx) ->
  Api.Tx era
decrementTx scriptRegistry vk (seedTxIn, headId) headParameters (headInput, headOutput) snapshot signatures =
  Builder.buildPartialTransaction $
    Exp.defaultTxBodyContent
      & Builder.addInputs [(headInput, headWitness)]
      & Exp.setTxInsReference (Exp.TxInsReference [headScriptRef] Set.empty)
      & Builder.addOutputs (headOutput' : map Builder.fromHeadOutput decommitOutputs)
      & Exp.setTxExtraKeyWits (Exp.TxExtraKeyWitnesses [verificationKeyHash vk])
      & Exp.setTxMetadata (mkHydraHeadV2TxName "DecrementTx")
 where
  headRedeemer =
    toScriptData $
      Head.Decrement
        Head.DecrementRedeemer
          { signature = toPlutusSignatures signatures
          , snapshotNumber = fromIntegral number
          , numberOfDecommitOutputs =
              fromIntegral $ maybe 0 UTxO.size utxoToDecommit
          , appliedAccumulatorHash = toBuiltin $ Accumulator.getAccumulatorHash appliedAccumulator
          , commitOutputsHash = toBuiltin $ Snapshot.commitOutputsHash snapshot
          }

  decrementAccumulatorHash = Accumulator.getAccumulatorHash accumulator

  HeadParameters{parties, contestationPeriod, depositPeriod} = headParameters

  headOutput' =
    headOutput
      & modifyTxOutDatum (const headDatumAfter)
      & modifyTxOutValue (\v -> v <> negateValue decomittedValue)

  decomittedValue = foldMap txOutValue decommitOutputs

  decommitOutputs = maybe [] UTxO.txOutputs utxoToDecommit

  headScriptRef = fst (headReference scriptRegistry)

  headWitness =
    Builder.spendingWitness (PReferenceScript headScriptRef) headRedeemer

  prevHeadAdaOverhead =
    case fromScriptData =<< txOutScriptData (fromCtxUTxOTxOut headOutput) of
      Just (Head.Open Head.OpenDatum{headAdaOverhead}) -> headAdaOverhead
      _ -> 0

  headDatumAfter =
    mkTxOutDatumInline $
      Head.Open
        Head.OpenDatum
          { headSeed = toPlutusTxOutRef seedTxIn
          , Head.parties = partyToChain <$> parties
          , contestationPeriod = ContestationPeriod.toChain contestationPeriod
          , depositPeriod = DepositPeriod.toChain depositPeriod
          , headId = toPlutusCurrencySymbol headId
          , version = toInteger version + 1
          , accumulatorHash = toBuiltin decrementAccumulatorHash
          , headAdaOverhead = prevHeadAdaOverhead
          }

  Snapshot{utxoToDecommit, number, version, accumulator, appliedAccumulator} = snapshot

-- * Observation

data DecrementObservation = DecrementObservation
  { headId :: HeadId
  , newVersion :: SnapshotVersion
  , distributedUTxO :: UTxO
  , snapshotNumber :: SnapshotNumber
  , signatures :: MultiSignature (Snapshot Tx)
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

observeDecrementTx ::
  UTxO ->
  Tx ->
  Maybe DecrementObservation
observeDecrementTx utxo tx = do
  let inputUTxO = resolveInputsUTxO utxo tx
  (headInput, headOutput) <- findTxOutByScript inputUTxO Head.validatorScript
  redeemer <- findRedeemerSpending tx headInput
  oldHeadDatum <- txOutScriptData $ fromCtxUTxOTxOut headOutput
  datum <- fromScriptData oldHeadDatum
  headId <- findStateToken headOutput
  case (datum, redeemer) of
    (Head.Open{}, Head.Decrement Head.DecrementRedeemer{signature, snapshotNumber, numberOfDecommitOutputs}) -> do
      (_, newHeadOutput) <- findTxOutByScript (utxoFromTx tx) Head.validatorScript
      newHeadDatum <- txOutScriptData $ fromCtxUTxOTxOut newHeadOutput
      case fromScriptData newHeadDatum of
        Just (Head.Open Head.OpenDatum{version}) ->
          pure
            DecrementObservation
              { headId
              , newVersion = fromChainSnapshotVersion version
              , distributedUTxO =
                  let inputs = mkTxIn tx <$> [1 ..]
                      outputs =
                        toCtxUTxOTxOut <$> txOuts' tx
                          & drop 1 -- NOTE: Head output must be in first position
                          & take (fromIntegral numberOfDecommitOutputs)
                   in UTxO.fromList $ zip inputs outputs
              , snapshotNumber = fromChainSnapshotNumber snapshotNumber
              , signatures = observedSignatures signature
              }
        _ -> Nothing
    _ -> Nothing
