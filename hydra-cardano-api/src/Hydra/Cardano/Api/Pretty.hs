-- | Pretty printing transactions and utxo's
module Hydra.Cardano.Api.Pretty where

import Hydra.Cardano.Api qualified as Api
import Hydra.Cardano.Api.Prelude

import Cardano.Api.UTxO qualified as UTxO
import Cardano.Binary (serialize)
import Cardano.Ledger.Alonzo.Scripts qualified as Ledger
import Cardano.Ledger.Alonzo.TxWits qualified as Ledger
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger
import Cardano.Ledger.Hashes qualified as Ledger
import Cardano.Ledger.Keys qualified as Ledger
import Control.Lens ((^.))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BL
import Data.List (intercalate, sort)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import GHC.IsList (IsList (..))
import Hydra.Cardano.Api.ScriptData (fromLedgerData)

-- | Obtain a human-readable pretty text representation of a transaction.
renderTx :: Api.Tx -> String
renderTx = renderTxWithUTxO mempty

renderUTxO :: (TxIn, TxOut ctx era) -> Text
renderUTxO (k, TxOut _ (txOutValueToValue -> v) _ _) =
  T.drop 54 (renderTxIn k) <> " ↦ " <> renderValue v

-- | Pretty print a transaction output datum.
prettyDatumUtxo :: Api.TxOutDatum ctx -> String
prettyDatumUtxo = \case
  TxOutDatumNone ->
    "TxOutDatumNone"
  TxOutDatumHash _ h ->
    "TxOutDatumHash " <> show h
  TxOutDatumInline _ scriptData ->
    "TxOutDatumInline " <> prettyScriptData scriptData
  TxOutSupplementalDatum _ scriptData ->
    "TxOutSupplementalDatum " <> prettyScriptData scriptData
 where
  prettyScriptData =
    T.unpack . decodeUtf8 . BL.toStrict . Aeson.encode . scriptDataToJson ScriptDataJsonNoSchema

-- | Like 'renderTx', but uses the given UTxO to resolve inputs.
renderTxWithUTxO :: UTxO Era -> Api.Tx -> String
renderTxWithUTxO utxo tx =
  unlines $
    intercalate
      [""]
      [ pure $ show (Api.getTxId $ Api.getTxBody tx)
      , inputLines
      , collateralInputLines
      , referenceInputLines
      , outputLines
      , totalCollateralLines
      , returnCollateralLines
      , feeLines
      , validityLines
      , mintLines
      , scriptLines
      , datumLines
      , redeemerLines
      , requiredSignersLines
      , metadataLines
      ]
 where
  Api.ShelleyTxBody body scripts scriptsData auxiliary _validity = Api.getTxBody tx
  outs = Api.txOuts' tx
  inputs = Api.txIns' tx
  (lower, upper) = Api.fromLedgerValidityInterval (body ^. Ledger.vldtTxBodyL)

  inputLines =
    "== INPUTS (" <> show (length inputs) <> ")"
      : (("- " <>) . prettyTxIn <$> sort inputs)

  referenceInputLines =
    "== REFERENCE INPUTS (" <> show (length referenceInputs) <> ")"
      : (("- " <>) . prettyTxIn <$> sort referenceInputs)

  referenceInputs = fromShelleyTxIn <$> toList (body ^. Ledger.referenceInputsTxBodyL)

  collateralInputLines =
    "== COLLATERAL INPUTS (" <> show (length collateralInputs) <> ")"
      : (("- " <>) . prettyTxIn <$> sort collateralInputs)

  collateralInputs = fromShelleyTxIn <$> toList (body ^. Ledger.collateralInputsTxBodyL)

  prettyTxIn i =
    case UTxO.resolveTxIn i utxo of
      Nothing -> T.unpack $ renderTxIn i
      Just o ->
        T.unpack (renderTxIn i)
          <> ("\n      " <> prettyAddr (Api.txOutAddress o))
          <> ("\n      " <> prettyValue 1 (Api.txOutValue o))
          <> ("\n      " <> prettyDatumUtxo (Api.txOutDatum o))
          <> ("\n      " <> prettyReferenceScript (Api.txOutReferenceScript o))

  outputLines :: [String]
  outputLines =
    [ "== OUTPUTS (" <> show (length outs) <> ")"
    , "Total number of assets: " <> show totalNumberOfAssets
    ]
      <> (("- " <>) . prettyOut <$> outs)

  prettyOut :: Api.TxOut Api.CtxTx -> String
  prettyOut o =
    mconcat
      [ prettyAddr (Api.txOutAddress o)
      , "\n      " <> prettyValue 1 (Api.txOutValue o)
      , "\n      " <> prettyDatumUtxo (Api.txOutDatum o)
      , "\n      " <> prettyReferenceScript (Api.txOutReferenceScript o)
      ]

  prettyAddr = \case
    Api.ShelleyAddressInEra addr -> show addr
    Api.ByronAddressInEra addr -> show addr

  totalNumberOfAssets =
    let totalValue = foldMap Api.txOutValue outs
     in length $ toList totalValue

  totalCollateralLines :: [String]
  totalCollateralLines =
    [ "== TOTAL COLLATERAL"
    , show $ case body ^. Ledger.totalCollateralTxBodyL of
        Ledger.SNothing -> TxTotalCollateralNone
        Ledger.SJust amount -> TxTotalCollateral (babbageBasedEra @Era) amount
    ]

  returnCollateralLines :: [String]
  returnCollateralLines =
    [ "== RETURN COLLATERAL"
    , show $ case body ^. Ledger.collateralReturnTxBodyL of
        Ledger.SNothing -> TxReturnCollateralNone
        Ledger.SJust output -> TxReturnCollateral babbageBasedEra (Api.fromLedgerTxOut output :: TxOut CtxTx Era)
    ]

  feeLines :: [String]
  feeLines =
    [ "== FEE"
    , show $ Api.TxFeeExplicit (body ^. Ledger.feeTxBodyL)
    ]

  validityLines :: [String]
  validityLines =
    [ "== VALIDITY"
    , show lower
    , show upper
    ]

  mintLines =
    [ "== MINT/BURN\n" <> prettyValue 0 (Api.txMintedValue tx)
    ]

  prettyValue n =
    T.unpack . T.replace " + " indent . renderValue
   where
    indent = "\n  " <> T.replicate n "    "

  prettyReferenceScript = \case
    Api.ReferenceScriptNone ->
      "ReferenceScriptNone"
    (Api.ReferenceScript (Api.ScriptInAnyLang l s)) ->
      "ReferenceScript " <> show l <> " " <> show (serialiseToRawBytesHexText (hashScript s))

  scriptLines =
    [ "== SCRIPTS (" <> show (length scripts) <> ")"
    , "Total size (bytes):  " <> show totalScriptSize
    ]
      <> (("- " <>) . prettyScript <$> scripts)

  totalScriptSize = sum $ BL.length . serialize <$> scripts

  prettyScript :: Ledger.Script LedgerEra -> String
  prettyScript script =
    "Script (" <> show (Ledger.hashScript script) <> ")"

  datumLines = case scriptsData of
    Api.TxBodyNoScriptData -> []
    (Api.TxBodyScriptData (Ledger.TxDats dats) _) ->
      "== DATUMS (" <> show (length dats) <> ")"
        : (("- " <>) . showDatumAndHash <$> Map.toList dats)

  showDatumAndHash :: (Ledger.SafeHash i, Ledger.Data era) -> String
  showDatumAndHash (k, v) =
    mconcat
      [ show (Ledger.extractHash k)
      , "\n  "
      , prettyScriptData (fromLedgerData v)
      ]

  prettyScriptData =
    T.unpack . decodeUtf8 . BL.toStrict . Aeson.encode . scriptDataToJson ScriptDataJsonNoSchema

  redeemerLines = case scriptsData of
    Api.TxBodyNoScriptData -> []
    (Api.TxBodyScriptData _ re) ->
      let rdmrs = Map.toList $ Ledger.unRedeemers re
       in "== REDEEMERS (" <> show (length rdmrs) <> ")"
            : (("- " <>) . prettyRedeemer <$> rdmrs)

  prettyRedeemer :: forall p era. Show p => (p, (Ledger.Data era, Ledger.ExUnits)) -> String
  prettyRedeemer (purpose, (redeemerData, redeemerBudget)) =
    unwords
      [ show purpose
      , mconcat
          [ "( cpu = " <> show (Ledger.exUnitsSteps redeemerBudget)
          , ", mem = " <> show (Ledger.exUnitsMem redeemerBudget) <> " )"
          ]
      , "\n  " <> prettyScriptData (fromLedgerData redeemerData)
      ]

  requiredSignersLines =
    "== REQUIRED SIGNERS" : case toList (body ^. Ledger.reqSignerHashesTxBodyL) of
      [] -> ["[]"]
      hashes -> ("- " <>) . show . PaymentKeyHash . Ledger.coerceKeyRole <$> hashes

  metadataLines =
    [ "== METADATA"
    , show $ case auxiliary of
        Nothing -> Api.TxMetadataNone
        Just (Ledger.AlonzoTxAuxData metadata _ _) -> Api.TxMetadataInEra $ TxMetadata $ fromShelleyMetadata metadata
    ]
