module Hydra.Tx.Fanout where

import Hydra.Cardano.Api

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Data.Set qualified as Set
import Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import Hydra.Contract.Head qualified as Head
import Hydra.Contract.HeadState qualified as Head
import Hydra.Contract.MintAction (MintAction (..))
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Tx.Accumulator (HydraAccumulator)
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.HeadId (HeadId)
import Hydra.Tx.IsTx (combinedUTxO)
import Hydra.Tx.ScriptRegistry (ScriptRegistry (..))
import Hydra.Tx.Utils (findStateToken, headTokensFromValue, mkHydraHeadV2TxName)
import PlutusLedgerApi.V3 (toBuiltin)
import PlutusTx.Builtins (bls12_381_G1_uncompress)

-- * Creation

-- | Create the fanout transaction, which distributes the closed state
-- accordingly. The head validator allows fanout only > deadline, so we need
-- to set the lower bound to be deadline + 1 slot.
fanoutTx ::
  (Exp.IsEra era, IsShelleyBasedEra era) =>
  -- | Published Hydra scripts to reference.
  ScriptRegistry ->
  -- | Snapshotted UTxO to fanout on layer 1
  UTxO ->
  -- | Snapshotted commit UTxO to fanout on layer 1
  Maybe UTxO ->
  -- | Snapshotted decommit UTxO to fanout on layer 1
  Maybe UTxO ->
  -- | Everything needed to spend the Head state-machine output.
  (TxIn, Api.TxOut CtxUTxO era) ->
  -- | Contestation deadline as SlotNo, used to set lower tx validity bound.
  SlotNo ->
  -- | Minting Policy script, made from initial seed
  PlutusScript ->
  Either Text (Api.Tx era)
fanoutTx scriptRegistry utxo utxoToCommit utxoToDecommit (headInput, Api.TxOut _ headValue _ _) deadlineSlotNo headTokenScript = do
  fanoutProof <- computeFanoutProof
  pure $
    Builder.buildPartialTransaction $
      Exp.defaultTxBodyContent
        & Builder.addInputs [(headInput, headWitness fanoutProof)]
        & Exp.setTxInsReference (Exp.TxInsReference [headScriptRef, crsScriptRef] Set.empty)
        -- Three ascending groups rather than one pass over 'allToFanout': the
        -- order outputs appear in is part of the transaction, and while the
        -- on-chain checks are order-independent, observers are not. Each group
        -- drops what the groups before it already emitted, so the whole list is
        -- a permutation of 'allToFanout' whatever the inputs.
        & Builder.addOutputs (orderedTxOutsToFanout <> orderedTxOutsToCommit <> orderedTxOutsToDecommit)
        & Builder.burnAssets headTokenScript Burn headTokens
        & Exp.setTxValidityLowerBound (deadlineSlotNo + 1)
        & Exp.setTxMetadata (mkHydraHeadV2TxName "FanoutTx")
 where
  headWitness proof =
    Builder.spendingWitness (PReferenceScript headScriptRef) (headRedeemer proof)

  headScriptRef =
    fst (headReference scriptRegistry)

  crsScriptRef =
    fst (crsReference scriptRegistry)

  -- The closed datum commits to exactly the set the head still owes, which is
  -- what this transaction distributes, so the accumulator the proof is built
  -- against is the one over 'allToFanout'. The validator also requires the
  -- proof to be the empty-set commitment, i.e. nothing may be left out.
  accumulator =
    Accumulator.buildFromUTxO @Tx allToFanout

  -- Everything this transaction distributes. The on-chain check reads the
  -- membership proof against the first 'numberOfFanoutOutputs' outputs, so the
  -- count, the proof and the outputs all have to describe the same set; taking
  -- all three from here is what keeps them from drifting.
  allToFanout = combinedUTxO utxo utxoToCommit utxoToDecommit

  headRedeemer proof =
    toScriptData $
      Head.Fanout
        { numberOfFanoutOutputs = fromIntegral (UTxO.size allToFanout)
        , proof = proof
        , crsRef = toPlutusTxOutRef crsScriptRef
        }

  computeFanoutProof = do
    let crs = Accumulator.crsG1Points $ Accumulator.requiredCRSPointCount accumulator
    proofBytes <- Accumulator.createMembershipProofFromUTxO @Tx allToFanout accumulator crs
    pure $ bls12_381_G1_uncompress $ toBuiltin proofBytes

  headTokens =
    headTokensFromValue headTokenScript (txOutValueToValue headValue)

  orderedTxOutsToFanout =
    Builder.fromHeadOutput <$> UTxO.txOutputs utxo

  -- Emitting a group whole would repeat an output an earlier group already
  -- carried, and the validator reads its membership proof against the first
  -- 'numberOfFanoutOutputs' outputs, so a repeat inside that prefix is rejected
  -- as 'FanoutUTxOHashMismatch'. The sets are TxIn-disjoint everywhere a
  -- snapshot is built, so this subtracts nothing in practice; it is what makes
  -- the emitted count equal 'UTxO.size allToFanout' by construction rather than
  -- by that invariant holding.
  orderedTxOutsToCommit =
    case utxoToCommit of
      Nothing -> []
      Just commitUTxO ->
        Builder.fromHeadOutput <$> UTxO.txOutputs (commitUTxO `UTxO.difference` utxo)

  orderedTxOutsToDecommit =
    case utxoToDecommit of
      Nothing -> []
      Just decommitUTxO ->
        Builder.fromHeadOutput
          <$> UTxO.txOutputs (decommitUTxO `UTxO.difference` (utxo <> fold utxoToCommit))

-- | Create a partial fanout transaction that distributes a subset of UTxOs
-- and produces a 'FanoutProgress' head output with an updated accumulator.
-- Handles both Closed → FanoutProgress (first step) and FanoutProgress →
-- FanoutProgress (subsequent steps).
--
-- The continuing head output is the first output, followed by the distributed
-- UTxOs. No tokens are burned (that happens on the final full fanout).
partialFanoutTx ::
  (Exp.IsEra era, IsBabbageBasedEra era) =>
  -- | Published Hydra scripts to reference.
  ScriptRegistry ->
  -- | Subset of UTxOs to distribute in this partial fanout
  UTxO ->
  -- | Head state-machine output to spend
  (TxIn, Api.TxOut CtxUTxO era) ->
  -- | Contestation deadline as SlotNo, used to set lower tx validity bound.
  SlotNo ->
  -- | FanoutProgressDatum from the current head output (the caller converts ClosedDatum if needed)
  Head.FanoutProgressDatum ->
  -- | Remaining accumulator after removing the distributed subset
  HydraAccumulator ->
  Api.Tx era
partialFanoutTx scriptRegistry utxoToDistribute (headInput, headOutput) deadlineSlotNo progressDatum remainingAccumulator =
  Builder.buildPartialTransaction $
    Exp.defaultTxBodyContent
      & Builder.addInputs [(headInput, headWitness)]
      & Exp.setTxInsReference (Exp.TxInsReference [headScriptRef, crsScriptRef] Set.empty)
      & Builder.addOutputs (headOutputAfter : orderedDistributedOutputs)
      & Exp.setTxValidityLowerBound (deadlineSlotNo + 1)
      & Exp.setTxMetadata (mkHydraHeadV2TxName "PartialFanoutTx")
 where
  headWitness =
    Builder.spendingWitness (PReferenceScript headScriptRef) headRedeemer

  headScriptRef =
    fst (headReference scriptRegistry)

  crsScriptRef =
    fst (crsReference scriptRegistry)

  headRedeemer =
    toScriptData $
      Head.PartialFanout
        { numberOfPartialOutputs = fromIntegral (UTxO.size utxoToDistribute)
        , crsRef = toPlutusTxOutRef crsScriptRef
        }

  -- Continuing head output with FanoutProgressDatum and reduced value.
  -- The head output value is reduced by the sum of distributed output values,
  -- satisfying the on-chain mustConserveValue check:
  --   headInValue == headOutValue <> foldMap txOutValue distributedOutputs
  headOutputAfter =
    modifyTxOutDatum (const headDatumAfter) $
      modifyTxOutValue (<> negateValue distributedValue) headOutput

  distributedValue = UTxO.totalValue utxoToDistribute

  Head.FanoutProgressDatum
    { Head.headId
    , Head.parties
    , Head.contestationDeadline
    , Head.headAdaOverhead
    } = progressDatum

  headDatumAfter =
    mkTxOutDatumInline $
      Head.FanoutProgress
        Head.FanoutProgressDatum
          { Head.headId
          , Head.parties
          , Head.contestationDeadline
          , Head.accumulatorCommitment = Accumulator.getAccumulatorCommitment remainingAccumulator
          , Head.headAdaOverhead
          }

  orderedDistributedOutputs =
    Builder.fromHeadOutput <$> UTxO.txOutputs utxoToDistribute

-- | Create the final partial fanout transaction that distributes all remaining
-- UTxOs and burns all head tokens. Transitions FanoutProgress → Final.
finalPartialFanoutTx ::
  (Exp.IsEra era, IsShelleyBasedEra era) =>
  -- | Published Hydra scripts to reference.
  ScriptRegistry ->
  -- | All remaining UTxOs to distribute in this final fanout
  UTxO ->
  -- | Accumulator the head output's datum commits to, i.e. exactly the UTxOs
  -- distributed here. The membership proof is against this, so the caller
  -- passing the accumulator it already verified against the datum is what
  -- makes the on-chain identity @A = P_distribute * G1@ hold.
  HydraAccumulator ->
  -- | Head state-machine output to spend
  (TxIn, Api.TxOut CtxUTxO era) ->
  -- | Contestation deadline as SlotNo, used to set lower tx validity bound.
  SlotNo ->
  -- | Minting Policy script, made from initial seed
  PlutusScript ->
  Either Text (Api.Tx era)
finalPartialFanoutTx scriptRegistry utxoToDistribute remainingAccumulator (headInput, Api.TxOut _ headValue _ _) deadlineSlotNo headTokenScript = do
  fanoutProof <- computeFanoutProof
  pure $
    Builder.buildPartialTransaction $
      Exp.defaultTxBodyContent
        & Builder.addInputs [(headInput, headWitness fanoutProof)]
        & Exp.setTxInsReference (Exp.TxInsReference [headScriptRef, crsScriptRef] Set.empty)
        & Builder.addOutputs orderedDistributedOutputs
        & Builder.burnAssets headTokenScript Burn headTokens
        & Exp.setTxValidityLowerBound (deadlineSlotNo + 1)
        & Exp.setTxMetadata (mkHydraHeadV2TxName "FinalPartialFanoutTx")
 where
  headWitness proof =
    Builder.spendingWitness (PReferenceScript headScriptRef) (headRedeemer proof)

  headScriptRef =
    fst (headReference scriptRegistry)

  crsScriptRef =
    fst (crsReference scriptRegistry)

  headRedeemer proof =
    toScriptData $
      Head.FinalPartialFanout
        { numberOfPartialOutputs = fromIntegral (UTxO.size utxoToDistribute)
        , proof = proof
        , crsRef = toPlutusTxOutRef crsScriptRef
        }

  computeFanoutProof = do
    let crs = Accumulator.crsG1Points $ Accumulator.requiredCRSPointCount remainingAccumulator
    proofBytes <- Accumulator.createMembershipProofFromUTxO @Tx utxoToDistribute remainingAccumulator crs
    pure $ bls12_381_G1_uncompress $ toBuiltin proofBytes

  headTokens =
    headTokensFromValue headTokenScript (txOutValueToValue headValue)

  orderedDistributedOutputs =
    Builder.fromHeadOutput <$> UTxO.txOutputs utxoToDistribute

-- * Observation

data FanoutObservation = FanoutObservation
  { headId :: HeadId
  , fanoutUTxO :: UTxO
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Identify a fanout tx by lookup up the input spending the Head output and
-- decoding its redeemer.
observeFanoutTx ::
  -- | A UTxO set to lookup tx inputs
  UTxO ->
  Tx ->
  Maybe FanoutObservation
observeFanoutTx utxo tx = do
  let inputUTxO = resolveInputsUTxO utxo tx
  (headInput, headOutput) <- findTxOutByScript inputUTxO Head.validatorScript
  headId <- findStateToken headOutput
  findRedeemerSpending tx headInput
    >>= \case
      Head.Fanout{numberOfFanoutOutputs} -> do
        let numDistributed = fromIntegral numberOfFanoutOutputs
        let fanoutUTxO = UTxO.fromList $ zip (mkTxIn tx <$> [0 ..]) (toCtxUTxOTxOut <$> take numDistributed (txOuts' tx))
        pure FanoutObservation{headId, fanoutUTxO}
      _ -> Nothing

data PartialFanoutObservation = PartialFanoutObservation
  { headId :: HeadId
  , distributedOutputs :: UTxO
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Identify a partial fanout tx by looking up the input spending the Head
-- output and decoding its redeemer as PartialFanout.
observePartialFanoutTx ::
  -- | A UTxO set to lookup tx inputs
  UTxO ->
  Tx ->
  Maybe PartialFanoutObservation
observePartialFanoutTx utxo tx = do
  let inputUTxO = resolveInputsUTxO utxo tx
  (headInput, headOutput) <- findTxOutByScript inputUTxO Head.validatorScript
  headId <- findStateToken headOutput
  findRedeemerSpending tx headInput
    >>= \case
      Head.PartialFanout{numberOfPartialOutputs} -> do
        let numDistributed = fromIntegral numberOfPartialOutputs
        let distributedOutputs =
              UTxO.fromList $
                zip
                  (mkTxIn tx <$> [1 ..])
                  (toCtxUTxOTxOut <$> take numDistributed (drop 1 (txOuts' tx)))
        pure PartialFanoutObservation{headId, distributedOutputs}
      _ -> Nothing

-- | Identify a final partial fanout tx by looking up the input spending the Head
-- output and decoding its redeemer as FinalPartialFanout.
-- Returns a FanoutObservation since this is the finalizing step.
observeFinalPartialFanoutTx ::
  -- | A UTxO set to lookup tx inputs
  UTxO ->
  Tx ->
  Maybe FanoutObservation
observeFinalPartialFanoutTx utxo tx = do
  let inputUTxO = resolveInputsUTxO utxo tx
  (headInput, headOutput) <- findTxOutByScript inputUTxO Head.validatorScript
  headId <- findStateToken headOutput
  findRedeemerSpending tx headInput
    >>= \case
      Head.FinalPartialFanout{numberOfPartialOutputs} -> do
        let numDistributed = fromIntegral numberOfPartialOutputs
        let fanoutUTxO = UTxO.fromList $ zip (mkTxIn tx <$> [0 ..]) (toCtxUTxOTxOut <$> take numDistributed (txOuts' tx))
        pure FanoutObservation{headId, fanoutUTxO}
      _ -> Nothing
