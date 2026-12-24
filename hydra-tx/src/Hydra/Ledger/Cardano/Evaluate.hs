{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use <$>" #-}

-- | Dependency-injected interface to phase-2 validation of transactions,
-- eg. evaluation of Plutus scripts.
--
-- This module provides parameterized evaluation functions that accept
-- protocol parameters, epoch info, and system start as explicit arguments.
--
-- __NOTE__: For convenience wrappers using test fixtures, see
-- 'Test.Hydra.Ledger.Cardano.Fixtures' which re-exports 'evaluateTx' and
-- 'evaluateTx'' for testing/benchmarking purposes.
module Hydra.Ledger.Cardano.Evaluate (
  -- * Evaluate transactions
  evaluateTxWith,
  evaluateTxWith',
  checkBudget,
  EvaluationError (..),
  EvaluationReport,
  renderEvaluationReport,
  usedExecutionUnits,
  estimateMinFeeWith,
) where

import Hydra.Prelude hiding (label)

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Alonzo.Scripts (exUnitsMem, exUnitsSteps, txscriptfee)
import Cardano.Ledger.Api (ppMaxTxExUnitsL, ppPricesL, ppTxFeeFixedL, ppTxFeePerByteL)
import Cardano.Ledger.Coin (Coin, CoinPerByte (..))
import Cardano.Ledger.Compactible (fromCompact)
import Cardano.Ledger.Core (PParams, getMinFeeTx)
import Cardano.Ledger.State (getMinFeeTxUtxo)
import Cardano.Ledger.Val (Val ((<+>), (<->)), (<×>))
import Cardano.Slotting.EpochInfo (EpochInfo)
import Cardano.Slotting.Time (SystemStart)
import Control.Lens ((.~))
import Control.Lens.Getter
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Hydra.Cardano.Api (
  ExecutionUnits (..),
  LedgerEpochInfo (..),
  ProtocolParametersConversionError,
  ScriptExecutionError,
  ScriptWitnessIndex,
  SerialiseAsCBOR (serialiseToCBOR),
  prettyError,
  shelleyBasedEra,
  toLedgerExUnits,
  toLedgerTx,
  toLedgerUTxO,
 )
import Prettyprinter (defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.Text (renderStrict)

-- * Evaluate transactions

-- | Evaluate transaction with explicit dependencies.
--
-- This is the dependency-injected version, allowing you to provide your own
-- 'SystemStart', 'EpochInfo', and 'PParams' instead of using hardcoded
-- test fixtures.
--
-- The maximum transaction execution units are read from the provided 'PParams'.
evaluateTxWith ::
  forall era.
  Exp.IsEra era =>
  SystemStart ->
  EpochInfo (Either Text) ->
  PParams (Exp.LedgerEra era) ->
  Api.Tx era ->
  UTxO.UTxO era ->
  Either EvaluationError EvaluationReport
evaluateTxWith sysStart epochInfo' pparams' tx utxo = Exp.obtainCommonConstraints (Exp.useEra @era) $ do
  let ledgerMaxUnits = pparams' ^. ppMaxTxExUnitsL
      maxUnits =
        ExecutionUnits
          { executionMemory = exUnitsMem ledgerMaxUnits
          , executionSteps = exUnitsSteps ledgerMaxUnits
          }
  evaluateTxWith' sysStart epochInfo' pparams' maxUnits tx utxo

-- | Like 'evaluateTxWith', but with a configurable maximum transaction
-- 'ExecutionUnits'.
evaluateTxWith' ::
  forall era.
  Exp.IsEra era =>
  SystemStart ->
  EpochInfo (Either Text) ->
  PParams (Exp.LedgerEra era) ->
  ExecutionUnits ->
  Api.Tx era ->
  UTxO.UTxO era ->
  Either EvaluationError EvaluationReport
evaluateTxWith' sysStart epochInfo' pparams' maxUnits tx utxo =
  Exp.obtainCommonConstraints (Exp.useEra @era) $
    let params = pparams' & ppMaxTxExUnitsL .~ toLedgerExUnits maxUnits
        report =
          (fmap . fmap) snd $
            Exp.evaluateTransactionExecutionUnits @era
              sysStart
              (LedgerEpochInfo epochInfo')
              params
              (toLedgerUTxO shelleyBasedEra utxo)
              (toLedgerTx tx)
     in if all isRight report
          then checkBudget maxUnits report
          else Right report

-- | Check the budget used by provided 'EvaluationReport' does not exceed given
-- maximum 'ExecutionUnits'.
checkBudget :: ExecutionUnits -> EvaluationReport -> Either EvaluationError EvaluationReport
checkBudget maxUnits report
  | usedMemory <= executionMemory maxUnits && usedCpu <= executionSteps maxUnits =
      Right report
  | otherwise =
      Left
        TransactionBudgetOverspent
          { used
          , available = maxUnits
          }
 where
  used@ExecutionUnits
    { executionMemory = usedMemory
    , executionSteps = usedCpu
    } = usedExecutionUnits report

-- | Errors returned by 'evaluateTx'.
data EvaluationError
  = TransactionBudgetOverspent {used :: ExecutionUnits, available :: ExecutionUnits}
  | PParamsConversion ProtocolParametersConversionError
  deriving stock (Show)

-- | Evaluation result for each of the included scripts. Either they failed
-- evaluation or used a number of 'ExecutionUnits'.
type EvaluationReport =
  (Map ScriptWitnessIndex (Either ScriptExecutionError ExecutionUnits))

-- | Render the 'EvaluationReport' as a pretty multi-line text.
renderEvaluationReport :: EvaluationReport -> Text
renderEvaluationReport =
  unlines . map render . Map.toList
 where
  render :: (ScriptWitnessIndex, Either ScriptExecutionError ExecutionUnits) -> Text
  render (ix, Right exunits) =
    "- " <> show ix <> " OK and used " <> show exunits
  render (ix, Left err) =
    unlines
      [ "- " <> show ix <> " FAIL with error: "
      , renderStrict $ layoutPretty defaultLayoutOptions $ prettyError err
      ]

-- | Get the total used 'ExecutionUnits' from an 'EvaluationReport'. Useful to
-- further process the result of 'evaluateTx'.
usedExecutionUnits :: EvaluationReport -> ExecutionUnits
usedExecutionUnits report =
  ExecutionUnits
    { executionMemory = usedMemory
    , executionSteps = usedCpu
    }
 where
  usedMemory = sum $ executionMemory <$> budgets

  usedCpu = sum $ executionSteps <$> budgets

  budgets = rights $ toList report

-- | Estimate minimum fee for given transaction and evaluated redeemers. Instead
-- of using the budgets from the transaction (which are usually set to 0 until
-- balancing), this directly computes the fee from transaction size, the units
-- of the 'EvaluationReport', and the era's reference-script charge.
--
-- The reference-script term is the ledger's own 'tierRefScriptFee' over the
-- scripts reachable from the given 'UTxO', so it tracks
-- 'minFeeRefScriptCostPerByte' and the tiering rule exactly. It matters for
-- every Hydra protocol transaction, which supplies its validator by reference
-- from the script registry rather than inline.
--
-- NOTE: This still under-estimates slightly, as there are no witnesses on this
-- 'Tx' yet; use the ledger's 'calcMinFeeTx' (as 'Hydra.Chain.Direct.Wallet'
-- does) when the actual fee to pay is needed.
estimateMinFeeWith ::
  forall era.
  Exp.IsEra era =>
  PParams (Exp.LedgerEra era) ->
  -- | UTxO the transaction's inputs (and reference inputs) resolve against,
  -- needed to size the reference scripts it pulls in.
  UTxO.UTxO era ->
  Api.Tx era ->
  EvaluationReport ->
  Coin
estimateMinFeeWith pparams' utxo tx evaluationReport =
  Exp.obtainCommonConstraints (Exp.useEra @era) $
    let txSize = BS.length $ serialiseToCBOR tx
        a = fromCompact . unCoinPerByte $ pparams' ^. ppTxFeePerByteL
        b = pparams' ^. ppTxFeeFixedL
        prices = pparams' ^. ppPricesL
        allExunits = foldMap toLedgerExUnits . rights $ toList evaluationReport
        ledgerTx = toLedgerTx tx
        -- Ask the ledger to price reference scripts without counting the
        -- transaction's placeholder execution budgets a second time.
        refScriptsFee =
          getMinFeeTxUtxo pparams' ledgerTx (toLedgerUTxO shelleyBasedEra utxo)
            <-> getMinFeeTx pparams' ledgerTx 0
     in (txSize <×> a <+> b) <+> txscriptfee prices allExunits <+> refScriptsFee
