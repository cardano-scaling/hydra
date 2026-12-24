-- | A mock implementation of a ledger using very simple UTxO transactions.
--
-- These transactions have a very simplified representation of unspent
-- transaction outputs being just integers, but already have inputs and outputs.
-- Transactions are validated against the current state of the ledger, so that
-- one transaction could at some point be invalid, then becomes valid because
-- some inputs it consumes are now available.
--
-- NOTE: There is no notion of time in this ledger, so transactions validation
-- will never depend on the L1 slot.
module Hydra.Ledger.Simple where

import Hydra.Prelude

import Codec.Serialise (serialise)
import Data.Aeson (
  object,
  withObject,
  (.:),
  (.=),
 )
import Data.Set qualified as Set
import Hydra.Chain.ChainState (ChainSlot, ChainStateType, IsChainState (..))
import Hydra.Ledger (Ledger (..), ValidationError (ValidationError))
import Hydra.Tx (IsTx (..))

-- * Simple transactions

type SimpleId = Integer

-- | Simple transaction.
-- A transaction is a 'SimpleId', a list of inputs and a list of outputs,
-- and it has no time validity.
data SimpleTx = SimpleTx
  { txSimpleId :: SimpleId
  , txInputs :: UTxOType SimpleTx
  , txOutputs :: UTxOType SimpleTx
  }
  deriving stock (Eq, Ord, Generic, Show)

instance ToJSON SimpleTx where
  toJSON tx =
    object
      [ "id" .= txId tx
      , "inputs" .= txInputs tx
      , "outputs" .= txOutputs tx
      ]

instance FromJSON SimpleTx where
  parseJSON = withObject "SimpleTx" $ \obj ->
    SimpleTx
      <$> (obj .: "id")
      <*> (obj .: "inputs")
      <*> (obj .: "outputs")

instance ToCBOR SimpleTx where
  toCBOR = genericToCBOR

instance FromCBOR SimpleTx where
  fromCBOR = genericFromCBOR

-- | A single output of a 'SimpleTx' having an integer identity and sole value.
newtype SimpleTxOut = SimpleTxOut {unSimpleTxOut :: Integer}
  deriving stock (Generic)
  deriving newtype (Eq, Ord, Show, Num, ToJSON, FromJSON)

instance ToCBOR SimpleTxOut where
  toCBOR = genericToCBOR

instance FromCBOR SimpleTxOut where
  fromCBOR = genericFromCBOR

instance IsTx SimpleTx where
  type TxIdType SimpleTx = SimpleId
  type TxInType SimpleTx = SimpleTxOut
  type TxOutType SimpleTx = SimpleTxOut
  type UTxOType SimpleTx = Set SimpleTxOut
  type ValueType SimpleTx = Int

  txId (SimpleTx tid _ _) = tid
  balance = Set.size
  isAdaOnly = const True
  hashUTxO = toStrict . foldMap (serialise . unSimpleTxOut)
  txIdBytes = toStrict . serialise
  utxoFromTx = txOutputs
  outputsOfUTxO = toList
  withoutUTxO = Set.difference

  utxoReferences = id
  firstMissingInput (SimpleTx _ ins _) utxo = find (`Set.notMember` utxo) ins
  withoutTxInputs (SimpleTx _ ins _) utxo = utxo `Set.difference` ins

  applyTxTo (SimpleTx _ ins outs) utxo = (utxo `Set.difference` ins) <> outs

  txSpendingUTxO utxo =
    SimpleTx
      { txSimpleId = 0
      , txInputs = utxo
      , txOutputs = mempty
      }

  filterUTxOByOutputs = Set.intersection

  removeOneOutputFromUTxO = Set.delete

  utxoToElement = toStrict . serialise . unSimpleTxOut

-- * Simple chain state

newtype SimpleChainState = SimpleChainState {slot :: ChainSlot}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)
  deriving newtype (Num)

instance ToCBOR SimpleChainState where
  toCBOR = genericToCBOR

instance FromCBOR SimpleChainState where
  fromCBOR = genericFromCBOR

instance IsChainState SimpleTx where
  type ChainPointType SimpleTx = ChainSlot
  type ChainStateType SimpleTx = SimpleChainState
  chainStatePoint = slot
  chainPointSlot = id

-- * A simple ledger

simpleLedger :: Ledger SimpleTx
simpleLedger =
  Ledger{applyTransactions}
 where
  -- NOTE: _slot is unused as SimpleTx transactions don't have a notion of time.
  applyTransactions :: Foldable t => p -> Set SimpleTxOut -> t SimpleTx -> Either (SimpleTx, ValidationError) (Set SimpleTxOut)
  applyTransactions _slot =
    foldlM $ \utxo tx@(SimpleTx _ ins outs) ->
      if ins `Set.isSubsetOf` utxo && utxo `Set.disjoint` outs
        then Right $ (utxo Set.\\ ins) `Set.union` outs
        else Left (tx, ValidationError "cannot apply transaction")
