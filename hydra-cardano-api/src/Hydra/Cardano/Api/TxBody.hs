module Hydra.Cardano.Api.TxBody where

import Hydra.Cardano.Api.Prelude

import Cardano.Api.Experimental qualified as Exp
import Cardano.Ledger.Alonzo.TxWits qualified as Ledger
import Cardano.Ledger.Api (
  AsItem (..),
  AsIx,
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
  forall a era.
  (Exp.IsEra era, Plutus.FromData a) =>
  Tx era ->
  TxIn ->
  Maybe a
findRedeemerSpending (ShelleyTx _ tx) txIn =
  Exp.obtainCommonConstraints (Exp.useEra @era) $ do
    ptr <- strictMaybeToMaybe $ redeemerPointer (tx ^. bodyTxL) (Ledger.SpendingPurpose . AsItem $ toLedgerTxIn txIn)
    lookupRedeemer ptr (tx ^. witsTxL . rdmrsTxWitsL)

--
-- Internals
--

lookupRedeemer ::
  (Ledger.AlonzoEraScript era, Plutus.FromData a) =>
  PlutusPurpose AsIx era ->
  Ledger.Redeemers era ->
  Maybe a
lookupRedeemer ptr (Ledger.Redeemers redeemers) = do
  (d, _exUnits) <- Map.lookup ptr redeemers
  Plutus.fromData $ Ledger.getPlutusData d

-- | The assets minted or burned by the transaction.
txMintedValue :: forall era. Exp.IsEra era => Tx era -> Value
txMintedValue (ShelleyTx _ tx) =
  Exp.obtainCommonConstraints (Exp.useEra @era) $
    Value.fromLedgerValue $
      Ledger.MaryValue 0 (tx ^. bodyTxL . Ledger.mintTxBodyL)
