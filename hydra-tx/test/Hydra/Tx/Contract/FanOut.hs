{-# LANGUAGE DuplicateRecordFields #-}
-- NOTE: Uses the TxBody/TxBodyContent API that cardano-api deprecated in favour of
-- Cardano.Api.Experimental; the migration is tracked separately.
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Hydra.Tx.Contract.FanOut where

import Hydra.Cardano.Api
import Hydra.Prelude hiding (label, toList)
import Test.Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import GHC.IsList (IsList (..))
import Hydra.Cardano.Api.Gen (genTxIn)
import Hydra.Contract.CRS qualified as CRS
import Hydra.Contract.Deposit (DepositRedeemer (Claim))
import Hydra.Contract.DepositError (DepositError (..))
import Hydra.Contract.Error (toErrorCode)
import Hydra.Contract.HeadError (HeadError (..))
import Hydra.Contract.HeadState qualified as Head
import Hydra.Contract.HeadTokens (mkHeadTokenScript)
import Hydra.Data.ContestationPeriod qualified as OnChain
import Hydra.Ledger.Cardano.Time (slotNoFromUTCTime, slotNoToUTCTime)
import Hydra.Plutus (depositValidatorScript)
import Hydra.Plutus.Extras (posixFromUTCTime)
import Hydra.Plutus.Orphans ()
import Hydra.Tx (ScriptRegistry (..), mkHeadId, registryUTxO)
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.DepositPeriod qualified as DP
import Hydra.Tx.Fanout (fanoutTx)
import Hydra.Tx.Init (mkHeadOutput)
import Hydra.Tx.Party (Party, partyToChain)
import Hydra.Tx.Utils (verificationKeyToOnChainId)
import PlutusLedgerApi.V3 (toBuiltin)
import PlutusTx.Builtins (bls12_381_G1_uncompress)
import Test.Hydra.Tx.Deposit (mkDepositOutput)
import Test.Hydra.Tx.Fixture (dperiod, slotLength, systemStart, testNetworkId, testPolicyId, testSeedInput)
import Test.Hydra.Tx.Gen (genAddressInEra, genForParty, genOutputFor, genScriptRegistry, genUTxOSized, genUTxOWithSimplifiedAddresses, genValue, genVerificationKey)
import Test.Hydra.Tx.Mutation (Mutation (..), SomeMutation (..), applyMutation, changeMintedTokens, replaceHeadAdaOverhead)
import Test.Hydra.Tx.Utils (adaOnly, splitUTxO)
import Test.QuickCheck (choose, elements, oneof, suchThat)
import Test.QuickCheck.Instances ()

scriptRegistry :: ScriptRegistry
scriptRegistry = genScriptRegistry `generateWith` 42

healthyFanoutTx :: (Tx, UTxO)
healthyFanoutTx =
  (tx, lookupUTxO)
 where
  lookupUTxO =
    UTxO.singleton healthyHeadInput healthyHeadOutput
      <> registryUTxO scriptRegistry

  tx =
    fromRight (error "FanOut healthy fixture: proof creation failed") $
      fanoutTx
        scriptRegistry
        (fst healthyFanoutSnapshotUTxO)
        Nothing
        (Just $ snd healthyFanoutSnapshotUTxO)
        (healthyHeadInput, healthyHeadOutput)
        healthySlotNo
        healthyHeadTokenScript

healthyHeadInput :: TxIn
healthyHeadInput = generateWith arbitrary 42

healthyHeadTokenScript :: PlutusScript
healthyHeadTokenScript = mkHeadTokenScript testSeedInput

healthyHeadOutput :: TxOut CtxUTxO
healthyHeadOutput =
  modifyTxOutValue (<> UTxO.totalValue healthyFanoutUTxO) $
    mkHeadOutput @CtxUTxO
      testNetworkId
      testPolicyId
      (verificationKeyToOnChainId <$> healthyParticipants)
      (mkTxOutDatumInline healthyFanoutDatum)

-- | A fanout whose snapshot set and decommit set share a 'TxIn', chosen so the
-- shared entry sorts /before/ the decommit set's own entry.
--
-- Unreachable through the node: the three sets a fanout draws from are pairwise
-- 'TxIn'-disjoint everywhere they are built (see
-- 'Hydra.HeadLogic.onOpenNetworkReqSn'). It is here because the outputs are
-- emitted as ascending groups while the redeemer's count and the membership
-- proof describe their union, and the validator checks the proof against the
-- first @numberOfFanoutOutputs@ outputs. Overlap makes that prefix reach into
-- the second group, and it fails with 'FanoutUTxOHashMismatch' whenever a
-- consumed entry is one an earlier group already emitted. Emitting each group
-- minus what precedes it makes the emitted list a permutation of the union for
-- any inputs, so the prefix is the proven set by construction.
fanoutTxWithOverlappingSets :: (Tx, UTxO)
fanoutTxWithOverlappingSets =
  (tx, UTxO.singleton healthyHeadInput headOutput <> registryUTxO scriptRegistry)
 where
  -- Shared entry first, so it is the one the prefix reaches for. Taking the
  -- decommit set's own entry from further up the ordering is what distinguishes
  -- this from 'healthyFanoutSnapshotUTxO', whose non-shared entry is the
  -- smallest of all and therefore always consumed before any duplicate.
  (shared, ownToFanout, ownToDecommit) =
    case UTxO.toList healthyFanoutUTxO of
      a : _ : c : d : _ -> (a, c, d)
      _ -> error "FanOut overlapping fixture: healthyFanoutUTxO has too few entries"

  utxo = UTxO.fromList [shared, ownToFanout]

  decommitUTxO = UTxO.fromList [shared, ownToDecommit]

  -- The set the closed datum commits to: the union, so the shared entry counts once.
  owedUTxO = utxo <> decommitUTxO

  headOutput =
    modifyTxOutValue (<> UTxO.totalValue owedUTxO) $
      mkHeadOutput @CtxUTxO
        testNetworkId
        testPolicyId
        (verificationKeyToOnChainId <$> healthyParticipants)
        (mkTxOutDatumInline (mkFanoutDatum (Accumulator.buildFromUTxO @Tx owedUTxO)))

  tx =
    fromRight (error "FanOut overlapping fixture: proof creation failed") $
      fanoutTx
        scriptRegistry
        utxo
        Nothing
        (Just decommitUTxO)
        (healthyHeadInput, headOutput)
        healthySlotNo
        healthyHeadTokenScript

-- | Variant of 'healthyFanoutTx' with a trailing wallet change output appended,
-- simulating a wallet-balanced transaction. The validator must still accept this
-- because 'numberOfFanoutOutputs' excludes the trailing output from the KZG check.
healthyFanoutTxWithWalletChange :: (Tx, UTxO)
healthyFanoutTxWithWalletChange =
  applyMutation (AppendOutput walletChangeOutput) healthyFanoutTx
 where
  walletChangeOutput :: TxOut CtxTx
  walletChangeOutput =
    TxOut
      (mkVkAddress testNetworkId walletVk)
      (lovelaceToValue 2_000_000)
      TxOutDatumNone
      ReferenceScriptNone
  walletVk = generateWith genVerificationKey 99

-- | At least four entries: 'fanoutTxWithOverlappingSets' needs a shared entry
-- plus one of its own for each of two groups, and picks them by position.
healthyFanoutUTxO :: UTxO
healthyFanoutUTxO =
  UTxO.map adaOnly $ generateWith (genUTxOWithSimplifiedAddresses `suchThat` \u -> UTxO.size u > 3) 42

healthySlotNo :: SlotNo
healthySlotNo = arbitrary `generateWith` 42

healthyContestationDeadline :: UTCTime
healthyContestationDeadline =
  slotNoToUTCTime systemStart slotLength $ healthySlotNo - 1

healthyFanoutSnapshotUTxO :: (UTxO, UTxO)
healthyFanoutSnapshotUTxO = splitUTxO healthyFanoutUTxO

-- | The accumulator the closed datum commits to: exactly what the fanout
-- distributes, i.e. the snapshot UTxO together with the (still pending)
-- decommit, which is 'healthyFanoutUTxO' as a whole.
healthyFanoutSnapshotAccumulator :: Accumulator.HydraAccumulator
healthyFanoutSnapshotAccumulator =
  Accumulator.buildFromUTxO @Tx healthyFanoutUTxO

crsSize :: Int
crsSize = Accumulator.requiredCRSPointCount healthyFanoutSnapshotAccumulator

healthyFanoutDatum :: Head.State
healthyFanoutDatum = mkFanoutDatum healthyFanoutSnapshotAccumulator

-- | A closed-head datum committing to the given accumulator. Everything except
-- the commitment is the healthy fixture's.
mkFanoutDatum :: Accumulator.HydraAccumulator -> Head.State
mkFanoutDatum accumulator =
  Head.Closed
    Head.ClosedDatum
      { snapshotNumber = 1
      , parties =
          partyToChain <$> healthyParties
      , contestationDeadline = posixFromUTCTime healthyContestationDeadline
      , contestationPeriod = healthyContestationPeriod
      , depositPeriod = DP.toChain dperiod
      , headId = toPlutusCurrencySymbol testPolicyId
      , contesters = []
      , version = 0
      , accumulatorCommitment =
          Accumulator.getAccumulatorCommitment accumulator
      , headAdaOverhead = 0
      }
 where
  healthyContestationPeriodSeconds = 10

  healthyContestationPeriod = OnChain.contestationPeriodFromDiffTime $ fromInteger healthyContestationPeriodSeconds

healthyParties :: [Party]
healthyParties =
  [ generateWith arbitrary i | i <- [1 .. 3]
  ]

healthyParticipants :: [VerificationKey PaymentKey]
healthyParticipants =
  genForParty genVerificationKey <$> healthyParties

data FanoutMutation
  = MutateValidityBeforeDeadline
  | -- | Meant to test that the minting policy is burning all PTs and ST present in tx
    MutateThreadTokenQuantity
  | MutateAddUnexpectedOutput
  | MutateFanoutOutputValue
  | -- | Swap a distributed output for one of EQUAL value at another address.
    -- Value conservation still holds, so only membership can reject it.
    MutateFanoutSwapEqualValueOutput
  | MutateDecommitOutputValue
  | -- | Inject an unrelated v_deposit input into a healthy Fanout.
    FanoutAbsorbForeignDeposit
  | -- | Change headAdaOverhead in the input ClosedDatum, breaking value conservation.
    MutateHeadAdaOverhead
  | -- | Correct CRS address + reference script but a NON-CANONICAL SRS datum.
    -- A substituted powers-of-tau setup lets a crafted fanout forge membership
    -- proofs and redirect funds, so the CRS datum content must be validated.
    MutateFanoutNonCanonicalCRS
  | -- | Leave one owed output out of the proven prefix, with a valid membership
    -- proof for the rest. Membership holds, but the quotient is then not the
    -- empty-set commitment: the closed datum commits to exactly the owed set, so
    -- a fanout may not omit any of it (GHSA-f825-9gwc-h5xq lockout angle).
    MutateFanoutOmitOutput
  deriving stock (Generic, Show, Enum, Bounded)

genFanoutMutation :: (Tx, UTxO) -> Gen SomeMutation
genFanoutMutation (tx, _utxo) =
  oneof
    [ -- Spec: Transaction is posted after contestation deadline tmin > tfinal .
      SomeMutation (pure $ toErrorCode LowerBoundBeforeContestationDeadline) MutateValidityBeforeDeadline . ChangeValidityInterval <$> do
        lb <- genSlotBefore $ slotNoFromUTCTime systemStart slotLength healthyContestationDeadline
        pure (TxValidityLowerBound lb, TxValidityNoUpperBound)
    , -- Spec: All tokens are burnt |{cid 7→ · 7→ −1} ∈ mint| = m′ + 1.
      SomeMutation (pure $ toErrorCode BurntTokenNumberMismatch) MutateThreadTokenQuantity <$> do
        (token, _) <- elements burntTokens
        changeMintedTokens tx (fromList [(token, 1)])
    , -- Spec: The first m outputs are distributing funds according to η. That is, the outputs exactly
      -- correspond to the UTxO canonically combined U
      SomeMutation (pure $ toErrorCode FanoutUTxOHashMismatch) MutateAddUnexpectedOutput . PrependOutput <$> do
        arbitrary >>= genOutputFor
    , -- Spec: The following n outputs are distributing funds according to η∆ .
      -- That is, the outputs exactly # correspond to the UTxO canonically combined U∆
      SomeMutation (pure $ toErrorCode FanoutUTxOHashMismatch) MutateFanoutOutputValue <$> do
        let outs = txOuts' tx
        let noOfUtxoToOutputs = size $ UTxO.toMap (fst healthyFanoutSnapshotUTxO)
        (ix, out) <- elements (zip [0 .. noOfUtxoToOutputs - 1] outs)
        value' <- genValue `suchThat` (/= txOutValue out)
        pure $ ChangeOutput (fromIntegral ix) (modifyTxOutValue (const value') out)
    , -- Spec: The following n outputs are distributing funds according to η∆.
      -- That is, the outputs exactly # correspond to the UTxO canonically combined U∆
      SomeMutation (pure $ toErrorCode FanoutUTxOHashMismatch) MutateDecommitOutputValue <$> do
        let outs = txOuts' tx
        let noOfUtxoToOutputs = size $ UTxO.toMap (fst healthyFanoutSnapshotUTxO)
        (ix, out) <- elements (zip [noOfUtxoToOutputs .. length outs - 1] (drop noOfUtxoToOutputs outs))
        value' <- genValue `suchThat` (/= txOutValue out)
        pure $ ChangeOutput (fromIntegral ix) (modifyTxOutValue (const value') out)
    , SomeMutation (pure $ toErrorCode FanoutUTxOHashMismatch) MutateFanoutSwapEqualValueOutput <$> do
        let outs = txOuts' tx
        (ix, out) <- elements (zip [0 .. UTxO.size healthyFanoutUTxO - 1] outs)
        address' <- genAddressInEra testNetworkId `suchThat` (/= txOutAddress out)
        pure $ ChangeOutput (fromIntegral ix) (modifyTxOutAddress (const address') out)
    , SomeMutation (pure $ toErrorCode HeadValueIsNotPreserved) MutateHeadAdaOverhead <$> do
        -- Changing headAdaOverhead in the input datum shifts the expected conservation
        -- baseline, so the on-chain headInValue == outputs + overhead check fails.
        wrongOverhead <- arbitrary `suchThat` (/= 0)
        pure $ ChangeInputHeadDatum (replaceHeadAdaOverhead wrongOverhead healthyFanoutDatum)
    , -- A CRS reference input at the correct address and reference script but carrying a
      -- non-canonical SRS datum must be rejected. Validating only the CRS location and
      -- not its datum lets an attacker publish a powers-of-tau setup whose tau they know;
      -- then proof = (1/P_S(tau))*commitment satisfies the membership pairing for ANY
      -- subset, defeating the check that pins which outputs a fanout distributes.
      --
      -- We witness the gap with a same-tau CRS carrying one extra G2 point: the pairing
      -- still succeeds (the MSM ignores points beyond the polynomial degree, as the
      -- published 30-point CRS is for small fanouts) while its datum bytes differ from
      -- the canonical CRS.
      SomeMutation (pure $ toErrorCode InvalidCRSDatum) MutateFanoutNonCanonicalCRS <$> do
        let ScriptRegistry{crsReference = (legitCRSIn, legitCRSOut)} = scriptRegistry
        substitutedCRSIn <- arbitrary `suchThat` (/= legitCRSIn)
        let substitutedCRSOut :: TxOut CtxUTxO
            substitutedCRSOut =
              TxOut
                (txOutAddress legitCRSOut)
                (txOutValue legitCRSOut)
                (Accumulator.createCRSG2Datum (Accumulator.defaultItems + 1))
                (mkScriptRef CRS.validatorScript)
            substitutedRedeemer =
              Head.Fanout
                { Head.numberOfFanoutOutputs = fromIntegral (UTxO.size healthyFanoutUTxO)
                , Head.proof = fanoutProof
                , Head.crsRef = toPlutusTxOutRef substitutedCRSIn
                }
        pure $
          Changes
            [ AddReferenceInput substitutedCRSIn substitutedCRSOut
            , ChangeHeadRedeemer substitutedRedeemer
            ]
    , pure $
        SomeMutation (pure $ toErrorCode FanoutIncomplete) MutateFanoutOmitOutput $
          let n = UTxO.size healthyFanoutUTxO - 1
              -- The proven prefix is the first n transaction outputs, whatever
              -- their TxIn was in the head; the proof is over their content.
              provenPrefix = UTxO.fromList $ zip (mkTxIn tx <$> [0 ..]) (toCtxUTxOTxOut <$> take n (txOuts' tx))
              partialProof =
                bls12_381_G1_uncompress $
                  toBuiltin $
                    either error id $
                      Accumulator.createMembershipProofFromUTxO @Tx
                        provenPrefix
                        healthyFanoutSnapshotAccumulator
                        (Accumulator.crsG1Points crsSize)
              ScriptRegistry{crsReference} = scriptRegistry
           in ChangeHeadRedeemer
                Head.Fanout
                  { Head.numberOfFanoutOutputs = fromIntegral n
                  , Head.proof = partialProof
                  , Head.crsRef = toPlutusTxOutRef (fst crsReference)
                  }
    , SomeMutation (pure $ toErrorCode HeadRedeemerNotIncrement) FanoutAbsorbForeignDeposit <$> do
        extraIn <- genTxIn
        extraDeposited <- UTxO.map adaOnly <$> genUTxOSized 1
        attackerVk <- genVerificationKey
        let
          -- Fanout has no upper bound by default; without a finite one
          -- the deposit validator short-circuits before the later guards.
          upperSlot = healthySlotNo + 1000
          upperUTC = slotNoToUTCTime systemStart slotLength upperSlot
          extraDeadline = addUTCTime (60 * 60 * 24) upperUTC
          extraDepositOut :: TxOut CtxUTxO
          extraDepositOut =
            mkDepositOutput
              testNetworkId
              (mkHeadId testPolicyId)
              extraDeposited
              extraDeadline
          attackerOut :: TxOut CtxTx
          attackerOut =
            TxOut
              (mkVkAddress testNetworkId attackerVk)
              (txOutValue extraDepositOut)
              TxOutDatumNone
              ReferenceScriptNone
        pure $
          Changes
            [ AddInput extraIn extraDepositOut (Just $ toScriptData Claim)
            , AppendOutput attackerOut
            , AddScript depositValidatorScript
            , ChangeValidityUpperBound (TxValidityUpperBound upperSlot)
            ]
    ]
 where
  burntTokens =
    case toList . txMintValueToValue . txMintValue $ getTxBodyContent $ txBody tx of
      [] -> error "expected minted value"
      v -> v

  genSlotBefore (SlotNo slot) = SlotNo <$> choose (0, slot)

  fanoutProof =
    bls12_381_G1_uncompress $
      toBuiltin $
        either error id $
          Accumulator.createMembershipProofFromUTxO @Tx
            healthyFanoutUTxO
            healthyFanoutSnapshotAccumulator
            (Accumulator.crsG1Points crsSize)
