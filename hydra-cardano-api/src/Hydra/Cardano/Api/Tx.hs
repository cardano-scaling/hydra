module Hydra.Cardano.Api.Tx (
  -- * Extras
  module Hydra.Cardano.Api.Tx,

  -- * Re-export normal Tx (any era)
  Tx,
)
where

import Hydra.Cardano.Api.Prelude

import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api (
  EraTx (mkBasicTx),
  inputsTxBodyL,
  mkBasicTxBody,
 )
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.Core (TxLevel (..))
import Control.Lens ((&), (.~))
import Data.Set qualified as Set
import Hydra.Cardano.Api.TxIn (toLedgerTxIn)

-- * Extras

-- | A signing key that can be either a normal 'PaymentKey' or an extended
-- 'PaymentExtendedKey' (BIP32-Ed25519, as produced by HD wallets like Daedalus
-- or hardware wallets).
data CardanoSigningKey
  = CardanoSigningKey (SigningKey PaymentKey)
  | CardanoExtendedSigningKey (SigningKey PaymentExtendedKey)

-- | Convert a 'CardanoSigningKey' to a 'ShelleyWitnessSigningKey' for use with
-- 'makeShelleyKeyWitness'.
toWitness :: CardanoSigningKey -> ShelleyWitnessSigningKey
toWitness (CardanoSigningKey sk) = WitnessPaymentKey sk
toWitness (CardanoExtendedSigningKey sk) = WitnessPaymentExtendedKey sk

-- | Derive the 'VerificationKey PaymentKey' from a 'CardanoSigningKey'.
-- For extended keys, this derives the extended verification key and then casts
-- it to a normal verification key (which preserves the key hash).
getCardanoPaymentVerificationKey :: CardanoSigningKey -> VerificationKey PaymentKey
getCardanoPaymentVerificationKey (CardanoSigningKey sk) = getVerificationKey sk
getCardanoPaymentVerificationKey (CardanoExtendedSigningKey sk) = castVerificationKey $ getVerificationKey sk

-- | Sign transaction using the provided secret key
-- It only works for tx not containing scripts.
-- You can't sign a script utxo with this.
signTx ::
  (IsShelleyBasedEra era, Exp.IsEra era) =>
  SigningKey PaymentKey ->
  Tx era ->
  Tx era
signTx = signTxWith . CardanoSigningKey

-- | Like 'signTx' but accepts a 'CardanoSigningKey', supporting both normal
-- and extended (HD wallet) payment keys.
signTxWith ::
  forall era.
  (IsShelleyBasedEra era, Exp.IsEra era) =>
  CardanoSigningKey ->
  Tx era ->
  Tx era
signTxWith csk (ShelleyTx _ tx) =
  Exp.obtainCommonConstraints (Exp.useEra @era) $
    let unsigned = Exp.UnsignedTx tx
        witness = Exp.makeKeyWitness (Exp.useEra @era) unsigned (toWitness csk)
        Exp.SignedTx signed = Exp.signTx (Exp.useEra @era) [] [witness] unsigned
     in fromLedgerTx signed

-- | Create a transaction spending all given `UTxO`.
txSpendingUTxO :: UTxO Era -> Tx Era
txSpendingUTxO utxo =
  fromLedgerTx $
    mkBasicTx
      ( mkBasicTxBody
          & inputsTxBodyL .~ (toLedgerTxIn `Set.map` inputs)
      )
 where
  inputs = UTxO.inputSet utxo

-- * Type Conversions

-- | Convert a cardano-api 'Tx' into a matching cardano-ledger 'Tx'.
toLedgerTx ::
  Tx era ->
  Ledger.Tx TopTx (ShelleyLedgerEra era)
toLedgerTx (ShelleyTx _era tx) = tx

-- | Convert a cardano-ledger's 'Tx' in the Babbage era into a cardano-api 'Tx'.
fromLedgerTx ::
  IsShelleyBasedEra era =>
  Ledger.Tx TopTx (ShelleyLedgerEra era) ->
  Tx era
fromLedgerTx =
  ShelleyTx shelleyBasedEra
