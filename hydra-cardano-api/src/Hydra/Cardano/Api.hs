-- | A Haskell API for Cardano, tailored to the Hydra project.
--
-- This package provides a wrapper around the @cardano-ledger@, @cardano-api@ and
-- @plutus@ libraries with extra utilities and function commonly used across the
-- Hydra project.
--
-- NOTE: We currently use Conway, so to ease
-- type signatures and notations, we specialize any type of the @cardano-api@
-- normally parameterized by an era to 'Era'. As a consequence,
-- we've defined pattern synonyms for most constructors in the @cardano-api@ to
-- also get rid of era witnesses.
--
-- NOTE: This module also uses the **latest plutus version** available
-- (currently 'PlutusScriptV3'). So make sure that you give it a plutus script
-- of the right version (e.g. when compiling and serializing plutus-tx).
module Hydra.Cardano.Api (
  -- * Common type-alias
  Era,
  LedgerEra,
  ledgerEraVersion,
  LedgerProtocolParameters (..),

  -- * Wrapped Types
  module Hydra.Cardano.Api,

  -- * Extras
  module Extras,

  -- * Re-exports from @cardano-api@
  module X,
) where

import Cardano.Api as X hiding (
  AddressInEra (..),
  AddressTypeInEra (..),
  BalancedTxBody (..),
  KeyWitness (..),
  PlutusScript,
  PlutusScriptSerialised,
  ReferenceScript (..),
  Script (..),
  ScriptInEra (..),
  ScriptLanguage (..),
  ScriptWitness (..),
  Tx (..),
  TxAuxScripts (..),
  TxBody (..),
  TxBodyContent (..),
  TxBodyScriptData (..),
  TxExtraKeyWitnesses (..),
  TxFee (..),
  TxIns,
  TxInsCollateral (..),
  TxInsReference (..),
  TxMetadataInEra (..),
  TxMintValue (..),
  TxOut (..),
  TxOutDatum (..),
  TxScriptValidity (..),
  TxValidityLowerBound (..),
  TxValidityUpperBound (..),
  UTxO (..),
  Witness (..),
  blue,
  defaultTxBodyContent,
  fromLedgerUTxO,
  fromLedgerValue,
  getTxBody,
  getTxBodyContent,
  getTxId,
  green,
  makeShelleyKeyWitness,
  makeSignedTransaction,
  queryEraHistory,
  queryProtocolParameters,
  queryStakePools,
  querySystemStart,
  red,
  scriptLanguageSupportedInEra,
  signShelleyTransaction,
  toLedgerValue,
  (<+>),
 )
import Cardano.Api.Ledger as X (
  PParams,
 )
import Hydra.Cardano.Api.Prelude (
  Era,
  LedgerEra,
  Map,
  ledgerEraVersion,
 )

import Hydra.Cardano.Api.AddressInEra as Extras
import Hydra.Cardano.Api.ChainPoint as Extras
import Hydra.Cardano.Api.ExecutionUnits as Extras
import Hydra.Cardano.Api.Hash as Extras
import Hydra.Cardano.Api.NetworkId ()
import Hydra.Cardano.Api.NetworkMagic ()
import Hydra.Cardano.Api.PolicyAssets ()
import Hydra.Cardano.Api.PolicyId as Extras
import Hydra.Cardano.Api.ReferenceScript as Extras
import Hydra.Cardano.Api.ScriptData as Extras
import Hydra.Cardano.Api.ScriptDatum as Extras
import Hydra.Cardano.Api.ScriptHash as Extras
import Hydra.Cardano.Api.Tx as Extras hiding (Tx)
import Hydra.Cardano.Api.TxBody as Extras
import Hydra.Cardano.Api.TxId ()
import Hydra.Cardano.Api.TxIn as Extras
import Hydra.Cardano.Api.TxOut as Extras
import Hydra.Cardano.Api.TxOutDatum as Extras
import Hydra.Cardano.Api.TxOutValue as Extras
import Hydra.Cardano.Api.UTxO as Extras
import Hydra.Cardano.Api.ValidityInterval as Extras
import Hydra.Cardano.Api.Value as Extras
import Hydra.Cardano.Api.Witness as Extras

import Cardano.Api qualified
import Cardano.Api.Experimental qualified as Exp
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes as X (Network)
import Cardano.Ledger.BaseTypes qualified as Ledger
import Cardano.Ledger.Core qualified as Ledger
import Cardano.Ledger.Credential qualified as Ledger
import Cardano.Ledger.Keys qualified as Ledger
import Control.Lens ((&), (.~), (^.))
import Data.ByteString.Short (ShortByteString)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Prelude

-- ** AddressInEra

type AddressInEra = Cardano.Api.AddressInEra Era
{-# COMPLETE ShelleyAddressInEra, ByronAddressInEra #-}

pattern ShelleyAddressInEra :: Address ShelleyAddr -> AddressInEra
pattern ShelleyAddressInEra{address} <-
  Cardano.Api.AddressInEra Cardano.Api.ShelleyAddressInEra{} address
  where
    ShelleyAddressInEra =
      Cardano.Api.AddressInEra ShelleyAddressInAnyEra

pattern ByronAddressInEra :: Address ByronAddr -> AddressInEra
pattern ByronAddressInEra{byronAddress} <-
  Cardano.Api.AddressInEra Cardano.Api.ByronAddressInAnyEra byronAddress
  where
    ByronAddressInEra =
      Cardano.Api.AddressInEra ByronAddressInAnyEra

-- ** AddressTypeInEra

type AddressTypeInEra addrType = Cardano.Api.AddressTypeInEra addrType Era
{-# COMPLETE ByronAddressInAnyEra, ShelleyAddressInAnyEra #-}

pattern ByronAddressInAnyEra :: AddressTypeInEra ByronAddr
pattern ByronAddressInAnyEra <-
  Cardano.Api.ByronAddressInAnyEra
  where
    ByronAddressInAnyEra =
      Cardano.Api.ByronAddressInAnyEra

pattern ShelleyAddressInAnyEra :: AddressTypeInEra ShelleyAddr
pattern ShelleyAddressInAnyEra <-
  Cardano.Api.ShelleyAddressInEra _
  where
    ShelleyAddressInAnyEra =
      Cardano.Api.ShelleyAddressInEra shelleyBasedEra

-- ** KeyWitness

type KeyWitness = Cardano.Api.KeyWitness Era
{-# COMPLETE ShelleyBootstrapWitness, ShelleyKeyWitness #-}

pattern ShelleyBootstrapWitness :: Ledger.BootstrapWitness -> KeyWitness
pattern ShelleyBootstrapWitness{shelleyBootstrapWitness} <-
  Cardano.Api.ShelleyBootstrapWitness _ shelleyBootstrapWitness
  where
    ShelleyBootstrapWitness =
      Cardano.Api.ShelleyBootstrapWitness shelleyBasedEra

pattern ShelleyKeyWitness :: Ledger.WitVKey Ledger.Witness -> KeyWitness
pattern ShelleyKeyWitness{shelleyKeyWitness} <-
  Cardano.Api.ShelleyKeyWitness _ shelleyKeyWitness
  where
    ShelleyKeyWitness =
      Cardano.Api.ShelleyKeyWitness shelleyBasedEra

-- | Whether a transaction carries a key witness for the payment credential of
-- the given address, i.e. whether it is signed by that address' owner.
--
-- This is how a transaction spending /from/ an address is recognised: inputs
-- are bare references, and resolving them needs the UTxO they were created in,
-- which a transaction on its own does not carry. Only key (not script)
-- credentials are matched.
isSignedByAddress :: AddressInEra -> Tx -> Bool
isSignedByAddress addr Tx{txKeyWitnesses} =
  case addr of
    Cardano.Api.AddressInEra (Cardano.Api.ShelleyAddressInEra _) (Cardano.Api.ShelleyAddress _ (Ledger.KeyHashObj keyHash) _) ->
      Ledger.asWitness keyHash `elem` witnessKeyHashes
    _ -> False
 where
  witnessKeyHashes =
    [Ledger.witVKeyHash w | ShelleyKeyWitness w <- txKeyWitnesses]

-- ** PlutusScript

type PlutusScript = Cardano.Api.PlutusScript PlutusScriptV3
{-# COMPLETE PlutusScriptSerialised #-}

pattern PlutusScriptSerialised :: ShortByteString -> PlutusScript
pattern PlutusScriptSerialised{plutusScriptSerialised} <-
  Cardano.Api.PlutusScriptSerialised plutusScriptSerialised
  where
    PlutusScriptSerialised =
      Cardano.Api.PlutusScriptSerialised

-- ** PoolId

-- | Stake pool identifier, as used by the stake pool queries and the
-- transaction balancing functions of @cardano-api@. The upstream alias is
-- no longer exported from "Cardano.Api".
type PoolId = Hash StakePoolKey

-- ** Script

type Script = Cardano.Api.Script PlutusScriptV3
{-# COMPLETE PlutusScript #-}

pattern PlutusScript :: PlutusScript -> Script
pattern PlutusScript{plutusScript} <-
  Cardano.Api.PlutusScript _ plutusScript
  where
    PlutusScript =
      Cardano.Api.PlutusScript PlutusScriptV3

-- ** ScriptInEra

type ScriptInEra = Cardano.Api.ScriptInEra Era

-- ** ScriptLanguage

type ScriptLanguage = Cardano.Api.ScriptLanguage PlutusScriptV3
{-# COMPLETE PlutusScriptLanguage #-}

pattern PlutusScriptLanguage :: ScriptLanguage
pattern PlutusScriptLanguage <-
  Cardano.Api.PlutusScriptLanguage _
  where
    PlutusScriptLanguage =
      Cardano.Api.PlutusScriptLanguage PlutusScriptV3

-- ** ScriptWitness

type ScriptWitness witCtx = Cardano.Api.ScriptWitness witCtx Era
{-# COMPLETE PlutusScriptWitness #-}

pattern PlutusScriptWitness ::
  PlutusScript ->
  ScriptDatum witctx ->
  ScriptRedeemer ->
  ExecutionUnits ->
  ScriptWitness witctx
pattern PlutusScriptWitness
  { plutusScriptWitnessScript
  , plutusScriptWitnessDatum
  , plutusScriptWitnessRedeemer
  , plutusScriptWitnessExecutionUnits
  } <-
  Cardano.Api.PlutusScriptWitness
    _
    PlutusScriptV3
    (PScript plutusScriptWitnessScript)
    plutusScriptWitnessDatum
    plutusScriptWitnessRedeemer
    plutusScriptWitnessExecutionUnits
  where
    PlutusScriptWitness =
      Cardano.Api.PlutusScriptWitness
        scriptLanguageInEra
        PlutusScriptV3
        . PScript

-- ** Tx

type Tx = Cardano.Api.Tx Era
{-# COMPLETE Tx #-}
{-# COMPLETE ShelleyTxBody #-}

pattern Tx :: TxBody -> [KeyWitness] -> Tx
pattern Tx{txBody, txKeyWitnesses} <- (transactionParts -> (txBody, txKeyWitnesses))
  where
    Tx body witnesses = makeSignedTransaction witnesses body

transactionParts :: Tx -> (TxBody, [KeyWitness])
transactionParts tx = (getTxBody tx, getTxWitnesses tx)

-- | Extract the unsigned transaction, retaining scripts, datums and redeemers.
getTxBody :: Tx -> TxBody
getTxBody (Cardano.Api.ShelleyTx _ tx) =
  Exp.UnsignedTx $
    tx
      & Ledger.witsTxL . Ledger.addrTxWitsL .~ Set.empty
      & Ledger.witsTxL . Ledger.bootAddrTxWitsL .~ Set.empty

getTxId :: TxBody -> TxId
getTxId (Exp.UnsignedTx tx) = fromShelleyTxId $ Ledger.txIdTxBody (tx ^. Ledger.bodyTxL)

makeSignedTransaction :: [KeyWitness] -> TxBody -> Tx
makeSignedTransaction witnesses unsigned =
  case Exp.signTx Exp.ConwayEra [w | ShelleyBootstrapWitness w <- witnesses] [w | ShelleyKeyWitness w <- witnesses] unsigned of
    Exp.SignedTx tx -> fromLedgerTx tx

pattern ShelleyTxBody ::
  Ledger.TxBody Ledger.TopTx LedgerEra ->
  [Ledger.Script LedgerEra] ->
  TxBodyScriptData ->
  Maybe (Ledger.AlonzoTxAuxData LedgerEra) ->
  TxScriptValidity ->
  TxBody
pattern ShelleyTxBody body scripts scriptData auxiliary validity <-
  (unsignedTransactionParts -> (body, scripts, scriptData, auxiliary, validity))
  where
    ShelleyTxBody body scripts scriptData auxiliary validity =
      Exp.UnsignedTx $
        Ledger.mkBasicTx body
          & Ledger.witsTxL . Ledger.scriptTxWitsL .~ Map.fromList [(Ledger.hashScript script, script) | script <- scripts]
          & Ledger.witsTxL . Ledger.datsTxWitsL .~ case scriptData of
            TxBodyNoScriptData -> mempty
            TxBodyScriptData datums _ -> datums
          & Ledger.witsTxL . Ledger.rdmrsTxWitsL .~ case scriptData of
            TxBodyNoScriptData -> mempty
            TxBodyScriptData _ redeemers -> redeemers
          & Ledger.auxDataTxL .~ Ledger.maybeToStrictMaybe auxiliary
          & Ledger.isPhase2ValidTxL .~ case validity of
            TxScriptValidity ScriptInvalid -> Ledger.Phase2Invalid
            _ -> Ledger.Phase2Valid

unsignedTransactionParts :: TxBody -> (Ledger.TxBody Ledger.TopTx LedgerEra, [Ledger.Script LedgerEra], TxBodyScriptData, Maybe (Ledger.AlonzoTxAuxData LedgerEra), TxScriptValidity)
unsignedTransactionParts (Exp.UnsignedTx tx) =
  ( tx ^. Ledger.bodyTxL
  , Map.elems $ tx ^. Ledger.witsTxL . Ledger.scriptTxWitsL
  , TxBodyScriptData (tx ^. Ledger.witsTxL . Ledger.datsTxWitsL) (tx ^. Ledger.witsTxL . Ledger.rdmrsTxWitsL)
  , Ledger.strictMaybeToMaybe $ tx ^. Ledger.auxDataTxL
  , TxScriptValidity $ case tx ^. Ledger.isPhase2ValidTxL of
      Ledger.Phase2Valid -> ScriptValid
      Ledger.Phase2Invalid -> ScriptInvalid
  )

signShelleyTransaction :: TxBody -> [ShelleyWitnessSigningKey] -> Tx
signShelleyTransaction body keys = makeSignedTransaction (makeShelleyKeyWitness body <$> keys) body

-- ** TxBody

-- | An unsigned transaction includes its script witnesses as well as its body.
type TxBody = Exp.UnsignedTx LedgerEra

txSignerHashes :: Tx -> Set.Set (Hash PaymentKey)
txSignerHashes tx =
  Set.fromList
    [ PaymentKeyHash (Ledger.coerceKeyRole (Ledger.witVKeyHash w))
    | ShelleyKeyWitness w <- txKeyWitnesses tx
    ]

-- ** TxBodyScriptData

type TxBodyScriptData = Cardano.Api.TxBodyScriptData Era
{-# COMPLETE TxBodyNoScriptData, TxBodyScriptData #-}

pattern TxBodyNoScriptData :: TxBodyScriptData
pattern TxBodyNoScriptData <-
  Cardano.Api.TxBodyNoScriptData
  where
    TxBodyNoScriptData =
      Cardano.Api.TxBodyNoScriptData

pattern TxBodyScriptData ::
  Ledger.TxDats (ShelleyLedgerEra Era) ->
  Ledger.Redeemers (ShelleyLedgerEra Era) ->
  TxBodyScriptData
pattern TxBodyScriptData{txBodyScriptDatums, txBodyScriptRedeemers} <-
  Cardano.Api.TxBodyScriptData _ txBodyScriptDatums txBodyScriptRedeemers
  where
    TxBodyScriptData =
      Cardano.Api.TxBodyScriptData alonzoBasedEra

-- ** TxFee

type TxFee = Cardano.Api.TxFee Era
{-# COMPLETE TxFeeExplicit #-}

pattern TxFeeExplicit :: Coin -> TxFee
pattern TxFeeExplicit{txFeeExplicit} <-
  Cardano.Api.TxFeeExplicit _ txFeeExplicit
  where
    TxFeeExplicit =
      Cardano.Api.TxFeeExplicit shelleyBasedEra

-- ** TxIns

type TxIns build = [(TxIn, BuildTxWith build (Cardano.Api.Witness WitCtxTxIn Era))]

-- ** TxMetadataInEra

type TxMetadataInEra = Cardano.Api.TxMetadataInEra Era
{-# COMPLETE TxMetadataNone, TxMetadataInEra #-}

pattern TxMetadataNone :: TxMetadataInEra
pattern TxMetadataNone <-
  Cardano.Api.TxMetadataNone
  where
    TxMetadataNone =
      Cardano.Api.TxMetadataNone

pattern TxMetadataInEra :: TxMetadata -> TxMetadataInEra
pattern TxMetadataInEra{txMetadataInEra} <-
  Cardano.Api.TxMetadataInEra _ txMetadataInEra
  where
    TxMetadataInEra =
      Cardano.Api.TxMetadataInEra shelleyBasedEra

-- ** TxOut

type TxOut ctx = Cardano.Api.TxOut ctx Era
{-# COMPLETE TxOut #-}

-- | TxOut specialized for 'Era'
pattern TxOut :: AddressInEra -> Value -> TxOutDatum ctx -> ReferenceScript -> TxOut ctx
pattern TxOut{txOutAddress, txOutValue, txOutDatum, txOutReferenceScript} <-
  Cardano.Api.TxOut
    txOutAddress
    (TxOutValueShelleyBased _ (Extras.fromLedgerValue -> txOutValue))
    txOutDatum
    txOutReferenceScript
  where
    TxOut addr value datum ref =
      Cardano.Api.TxOut
        addr
        (TxOutValueShelleyBased shelleyBasedEra (Extras.toLedgerValue value))
        datum
        ref

-- ** ReferenceScript

type ReferenceScript = Cardano.Api.ReferenceScript Era
{-# COMPLETE ReferenceScript, ReferenceScriptNone #-}

pattern ReferenceScript :: ScriptInAnyLang -> ReferenceScript
pattern ReferenceScript{referenceScript} <-
  Cardano.Api.ReferenceScript
    _
    referenceScript
  where
    ReferenceScript =
      Cardano.Api.ReferenceScript
        babbageBasedEra

pattern ReferenceScriptNone :: Cardano.Api.ReferenceScript Era
pattern ReferenceScriptNone <-
  Cardano.Api.ReferenceScriptNone
  where
    ReferenceScriptNone =
      Cardano.Api.ReferenceScriptNone

-- ** TxOutDatum

type TxOutDatum ctx = Cardano.Api.TxOutDatum ctx Era
{-# COMPLETE TxOutDatumNone, TxOutDatumHash, TxOutSupplementalDatum, TxOutDatumInline #-}

pattern TxOutDatumNone :: TxOutDatum ctx
pattern TxOutDatumNone <-
  Cardano.Api.TxOutDatumNone
  where
    TxOutDatumNone =
      Cardano.Api.TxOutDatumNone

pattern TxOutDatumHash :: Hash ScriptData -> TxOutDatum ctx
pattern TxOutDatumHash{txOutDatumHash} <-
  Cardano.Api.TxOutDatumHash _ txOutDatumHash
  where
    TxOutDatumHash =
      Cardano.Api.TxOutDatumHash alonzoBasedEra

pattern TxOutSupplementalDatum :: HashableScriptData -> TxOutDatum CtxTx
pattern TxOutSupplementalDatum{txOutDatumScriptData} <-
  Cardano.Api.TxOutSupplementalDatum _ txOutDatumScriptData
  where
    TxOutSupplementalDatum =
      Cardano.Api.TxOutSupplementalDatum alonzoBasedEra

pattern TxOutDatumInline :: HashableScriptData -> TxOutDatum ctx
pattern TxOutDatumInline{txOutDatumInlineScriptData} <-
  Cardano.Api.TxOutDatumInline _ txOutDatumInlineScriptData
  where
    TxOutDatumInline =
      Cardano.Api.TxOutDatumInline babbageBasedEra

-- ** TxScriptValidity

type TxScriptValidity = Cardano.Api.TxScriptValidity Era
{-# COMPLETE TxScriptValidityNone, TxScriptValidity #-}

pattern TxScriptValidityNone :: TxScriptValidity
pattern TxScriptValidityNone <-
  Cardano.Api.TxScriptValidityNone
  where
    TxScriptValidityNone =
      Cardano.Api.TxScriptValidityNone

pattern TxScriptValidity :: ScriptValidity -> TxScriptValidity
pattern TxScriptValidity{txScriptValidity'} <-
  Cardano.Api.TxScriptValidity _ txScriptValidity'
  where
    TxScriptValidity =
      Cardano.Api.TxScriptValidity alonzoBasedEra

-- ** TxValidityLowerBound

type TxValidityLowerBound = Cardano.Api.TxValidityLowerBound Era
{-# COMPLETE TxValidityNoLowerBound, TxValidityLowerBound #-}

pattern TxValidityNoLowerBound :: TxValidityLowerBound
pattern TxValidityNoLowerBound <-
  Cardano.Api.TxValidityNoLowerBound
  where
    TxValidityNoLowerBound =
      Cardano.Api.TxValidityNoLowerBound

pattern TxValidityLowerBound :: SlotNo -> TxValidityLowerBound
pattern TxValidityLowerBound{lowerBound} <-
  Cardano.Api.TxValidityLowerBound _ lowerBound
  where
    TxValidityLowerBound =
      Cardano.Api.TxValidityLowerBound allegraBasedEra

-- ** TxValidityUpperBound

type TxValidityUpperBound = Cardano.Api.TxValidityUpperBound Era
{-# COMPLETE TxValidityNoUpperBound, TxValidityUpperBound #-}

pattern TxValidityNoUpperBound :: TxValidityUpperBound
pattern TxValidityNoUpperBound <-
  Cardano.Api.TxValidityUpperBound _ Nothing
  where
    TxValidityNoUpperBound =
      Cardano.Api.TxValidityUpperBound shelleyBasedEra Nothing

pattern TxValidityUpperBound :: SlotNo -> TxValidityUpperBound
pattern TxValidityUpperBound{upperBound} <-
  Cardano.Api.TxValidityUpperBound _ (Just upperBound)
  where
    TxValidityUpperBound =
      Cardano.Api.TxValidityUpperBound shelleyBasedEra . Just

-- ** Witness

type Witness witCtx = Cardano.Api.Witness witCtx Era
{-# COMPLETE ScriptWitness, KeyWitness #-}

pattern KeyWitness :: KeyWitnessInCtx ctx -> Witness ctx
pattern KeyWitness keyWitnessInCtx <-
  Cardano.Api.KeyWitness keyWitnessInCtx
  where
    KeyWitness = Cardano.Api.KeyWitness

pattern ScriptWitness :: ScriptWitnessInCtx ctx -> ScriptWitness ctx -> Witness ctx
pattern ScriptWitness scriptWitnessInCtx scriptWitness <-
  Cardano.Api.ScriptWitness scriptWitnessInCtx scriptWitness
  where
    ScriptWitness = Cardano.Api.ScriptWitness

makeShelleyKeyWitness :: TxBody -> ShelleyWitnessSigningKey -> KeyWitness
makeShelleyKeyWitness body = ShelleyKeyWitness . Exp.makeKeyWitness Exp.ConwayEra body

type UTxO = Cardano.Api.UTxO Era

{-# COMPLETE UTxO #-}
pattern UTxO ::
  Map TxIn (TxOut CtxUTxO) ->
  UTxO
pattern UTxO{utxo} <-
  Cardano.Api.UTxO utxo
  where
    UTxO =
      Cardano.Api.UTxO
