{-# OPTIONS_GHC -Wno-orphans #-}

module Hydra.Cardano.Api.TxIn where

import Hydra.Cardano.Api.Prelude

import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger
import Cardano.Ledger.Plutus (transSafeHash)
import Cardano.Ledger.TxIn qualified as Ledger
import Control.DeepSeq (deepseq)
import Control.Lens ((^.))
import Data.Set qualified as Set
import Data.Word (Word16)
import PlutusLedgerApi.V3 qualified as Plutus

-- * Extras

-- | Create a 'TxIn' (a.k.a UTXO) from a transaction and output index.
mkTxIn :: Tx era -> Word16 -> TxIn
mkTxIn (ShelleyTx era tx) index =
  shelleyBasedEraConstraints era $
    TxIn (fromShelleyTxId $ Ledger.txIdTxBody $ tx ^. Ledger.bodyTxL) (TxIx index)

-- | Attach some verification-key witness to a 'TxIn'.
withWitness :: TxIn -> (TxIn, BuildTxWith BuildTx (Witness WitCtxTxIn Era))
withWitness txIn =
  (txIn, BuildTxWith $ KeyWitness KeyWitnessForSpending)

-- | Force a 'TxIn' deeply. Both fields of 'TxIn' are lazy, so values built
-- e.g. by JSON parsing can retain thunks; forcing the transaction id hash and
-- the index is enough to reach normal form.
forceTxIn :: TxIn -> TxIn
forceTxIn txIn@(TxIn (TxId h) (TxIx ix)) = h `deepseq` ix `seq` txIn

-- | Access inputs of a transaction, as an ordered list.
txIns' :: Tx era -> [TxIn]
txIns' (ShelleyTx era tx) =
  shelleyBasedEraConstraints era $
    fromLedgerTxIn <$> Set.toAscList (tx ^. Ledger.bodyTxL . Ledger.inputsTxBodyL)

-- * Type Conversions

-- | Convert a cardano-ledger 'TxIn' into a cardano-api 'TxIn'
fromLedgerTxIn :: Ledger.TxIn -> TxIn
fromLedgerTxIn = fromShelleyTxIn

-- | Convert a cardano-api 'TxIn' into a cardano-ledger 'TxIn'
toLedgerTxIn :: TxIn -> Ledger.TxIn
toLedgerTxIn = toShelleyTxIn

-- | Convert a plutus' 'TxOutRef' into a cardano-api 'TxIn'.
-- NOTE: Returns 'Nothing' for invalid transaction hashes or output indices.
fromPlutusTxOutRef :: Plutus.TxOutRef -> Maybe TxIn
fromPlutusTxOutRef (Plutus.TxOutRef (Plutus.TxId bytes) ix) =
  (TxIn . TxId <$> safeHashFromBytes (Plutus.fromBuiltin bytes))
    <*> Ledger.txIxFromIntegral ix

-- | Convert a cardano-api 'TxIn' into a plutus 'TxOutRef'.
toPlutusTxOutRef :: TxIn -> Plutus.TxOutRef
toPlutusTxOutRef txIn =
  -- XXX: The upstream 'transTxIn' works only with the PlutusV1 type, so we
  -- needed to vendor its definition here.
  let (Ledger.TxIn (Ledger.TxId safe) txIx) = toLedgerTxIn txIn
   in Plutus.TxOutRef (Plutus.TxId $ transSafeHash safe) (toInteger $ Ledger.txIxToInt txIx)
