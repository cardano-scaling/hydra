module Hydra.Cardano.Api.TxBody where

import Hydra.Cardano.Api.Prelude

import Cardano.Ledger.Alonzo.TxWits qualified as Ledger
import Cardano.Ledger.Api (
  AsItem (..),
  AsIx,
  ConwayPlutusPurpose (..),
  PlutusPurpose,
  bodyTxL,
  rdmrsTxWitsL,
  witsTxL,
 )
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.Babbage.Core (redeemerPointer)
import Cardano.Ledger.BaseTypes (strictMaybeToMaybe)
import Cardano.Ledger.Mary.Value qualified as Ledger
import Control.Lens ((^.))
import Data.Map.Strict qualified as Map
import Hydra.Cardano.Api.TxIn (toLedgerTxIn)
import Hydra.Cardano.Api.Value qualified as Value
import PlutusLedgerApi.V3 qualified as Plutus

-- | Find and deserialise from 'ScriptData', a redeemer from the transaction
-- associated to the given input.
findRedeemerSpending ::
  Plutus.FromData a =>
  Tx Era ->
  TxIn ->
  Maybe a
findRedeemerSpending (ShelleyTx _ tx) txIn = do
  ptr <- strictMaybeToMaybe $ redeemerPointer (tx ^. bodyTxL) (ConwaySpending . AsItem $ toLedgerTxIn txIn)
  lookupRedeemer ptr (tx ^. witsTxL . rdmrsTxWitsL)

--
-- Internals
--

lookupRedeemer ::
  Plutus.FromData a =>
  PlutusPurpose AsIx LedgerEra ->
  Ledger.Redeemers LedgerEra ->
  Maybe a
lookupRedeemer ptr (Ledger.Redeemers redeemers) = do
  (d, _exUnits) <- Map.lookup ptr redeemers
  Plutus.fromData $ Ledger.getPlutusData d

-- | The assets minted or burned by the transaction.
txMintedValue :: Tx Era -> Value
txMintedValue (ShelleyTx _ tx) =
  Value.fromLedgerValue $ Ledger.MaryValue 0 (tx ^. bodyTxL . Ledger.mintTxBodyL)
