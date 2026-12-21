{-# LANGUAGE OverloadedRecordDot #-}

-- | Policy capabilities shared by the protocol rules and their interpreters.
module Hydra.UserValidation where

import Hydra.Cardano.Api (AddressInEra, Hash, PaymentKey, PolicyId, TxId)
import Hydra.Prelude
import Hydra.Tx (IsTx (TxIdType, UTxOType))

newtype PolicyFingerprint = PolicyFingerprint Text
  deriving stock (Eq, Show, Generic)
  deriving newtype (FromJSON, ToJSON, ToCBOR, FromCBOR)

data PolicyViolation
  = PolicyMintingViolation {invalidPolicyIds :: Set PolicyId, allowedPolicyIds :: Set PolicyId}
  | PolicyAssetsViolation {invalidPolicyIds :: Set PolicyId, allowedPolicyIds :: Set PolicyId}
  | MaxUTxOCountExceeded
      { actualCount :: Natural
      , maximumCount :: Natural
      }
  | MaxOutputValueAssetsExceeded
      { actualAssetCount :: Natural
      , maximumAssetCount :: Natural
      }
  | MaxOutputDatumSizeExceeded
      { actualDatumSize :: Natural
      , maximumDatumSize :: Natural
      }
  | ScriptAddressNotAllowed
      { rejectedScriptAddress :: AddressInEra
      }
  | DepositNotAllowed {rejectedDepositTxId :: TxId}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

instance ToCBOR PolicyViolation where
  toCBOR = genericToCBOR

instance FromCBOR PolicyViolation where
  fromCBOR = genericFromCBOR

-- | Abstract handle around utxo and tx types
data UserValidation tx = UserValidation
  { validateTransaction :: tx -> Either PolicyViolation ()
  , validateDeposit :: TxIdType tx -> Set (Hash PaymentKey) -> Either PolicyViolation ()
  , utxoValidation :: UTxOValidation tx
  }

-- | A policy result and functions for checking the next change to the UTxO.
--
-- Each update returns a new context. The caller reads 'policyResult' and
-- decides whether to continue from that context or keep the previous one.
--
-- This interface does not expose the UTxO or guarantee incremental checking.
-- Cardano's implementation reuses a summary of previously checked outputs,
-- updating only the contributions of outputs that change. This avoids
-- checking unchanged outputs again.
--
-- A failed result does not prevent further updates: a later transaction may
-- remove the violation. Transaction rules and ledger validity are checked
-- separately.
data PolicyContext tx = PolicyContext
  { policyResult :: Either PolicyViolation ()
  -- ^ Whether the outputs being checked pass the policy checks.
  , applyPolicyTx :: tx -> PolicyContext tx
  -- ^ Return a new context after spending the transaction's inputs and adding its outputs.
  , addPolicyUTxO :: UTxOType tx -> PolicyContext tx
  -- ^ Return a new context that also includes these incoming outputs.
  }

-- | Every policy supplies a way to create a context for checking outputs.
-- The node can reuse a context for its current outputs instead of creating
-- one for every transaction.
data UTxOValidation tx = UTxOValidation
  { preparePolicyUTxO :: UTxOType tx -> UTxOType tx -> PolicyContext tx
  -- ^ Create a context from active outputs (including reserved deposits), then
  -- outgoing decommit outputs.
  , localPolicyContext :: Maybe (PolicyContext tx)
  -- ^ Nothing means the node has not supplied a cached context yet.
  }

-- | Build a context even when its starting state violates policy: a subsequent
-- transaction can remove the offending outputs. Validation checks each result.
preparePolicyContext :: UserValidation tx -> UTxOType tx -> UTxOType tx -> PolicyContext tx
preparePolicyContext validation = validation.utxoValidation.preparePolicyUTxO

-- | The node supplies the context for its current local policy view. Pure
-- callers without a runtime cache construct the same view on demand.
localPolicyContextFor :: UserValidation tx -> (UTxOType tx, UTxOType tx) -> PolicyContext tx
localPolicyContextFor validation (utxo, outgoing) =
  fromMaybe
    (preparePolicyContext validation utxo outgoing)
    validation.utxoValidation.localPolicyContext
