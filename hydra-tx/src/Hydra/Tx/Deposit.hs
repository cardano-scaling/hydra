module Hydra.Tx.Deposit where

import Hydra.Cardano.Api
import Hydra.Prelude hiding (toList)

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api (AllegraEraTxBody (vldtTxBodyL), ValidityInterval (..), bodyTxL, outputsTxBodyL)
import Cardano.Ledger.Api qualified as Ledger
import Control.Lens ((.~), (^.))
import Data.Maybe.Strict (StrictMaybe (..), strictMaybeToMaybe)
import Data.Sequence.Strict qualified as StrictSeq
import GHC.IsList qualified as IsList
import Hydra.Contract.Commit qualified as Commit
import Hydra.Contract.Deposit qualified as Deposit
import Hydra.Plutus (depositValidatorScript)
import Hydra.Plutus.Extras.Time (posixFromUTCTime, posixToUTCTime)
import Hydra.Tx (CommitBlueprintTx (..), HeadId, currencySymbolToHeadId)
import Hydra.Tx.CommittedUTxO (CommittedUTxO, committedUTxO, parseCommittedUTxO, serializedCommits)
import Hydra.Tx.Utils (addMetadata, mkHydraHeadV2TxName)
import PlutusLedgerApi.V3 (POSIXTime)

-- * Construction

-- | Absolute recovery time recorded in the deposit datum.
newtype DepositDeadline = DepositDeadline UTCTime
  deriving stock (Eq)
  deriving newtype (Show)

-- | Builds a deposit transaction to lock funds into the v_deposit script.
depositTx ::
  HasCallStack =>
  NetworkId ->
  PParams LedgerEra ->
  PolicyId ->
  CommitBlueprintTx Tx ->
  -- | Slot to use as upper validity. Will mark the time of creation of the deposit.
  SlotNo ->
  -- | Deposit deadline from which onward the deposit can be recovered.
  DepositDeadline ->
  Maybe AddressInEra ->
  Either TxIn Tx
depositTx networkId pparams headId commitBlueprintTx upperSlot deadline changeAddress = do
  deposits <- parseCommittedUTxO $ case txOuts' blueprintTx of
    [] -> lookupUTxO
    outs@(_ : _) -> constructDepositUTxO (getTxId $ getTxBody blueprintTx) outs
  let depositOutput = toLedgerTxOut $ mkDepositOutput networkId headId deposits deadline
      blueprint =
        case txOuts' blueprintTx of
          [] ->
            -- When blueprint tx doesn't contain any outputs we just construct outputs taking the whole of lookupUTxO
            toLedgerTx blueprintTx
              & bodyTxL . outputsTxBodyL
                .~ StrictSeq.singleton depositOutput
          _ : _ ->
            case changeAddress of
              Nothing ->
                -- In case change address is not specified we expect to see a fully balanced blueprint tx so we
                -- just take all the outputs and replace the `TxIn` to the blueprint one.
                toLedgerTx blueprintTx
                  & bodyTxL . outputsTxBodyL
                    .~ StrictSeq.singleton depositOutput
              Just addr ->
                -- When change address is specified we balance the blueprint tx ourselves adding the change output to return to the user.
                let balance = Ledger.evalBalanceTxBody pparams (const Nothing) (const False)

                    partialTx =
                      fromLedgerTx $
                        toLedgerTx blueprintTx
                          & bodyTxL . outputsTxBodyL .~ StrictSeq.singleton depositOutput

                    completeUTxO = resolveInputsUTxO lookupUTxO blueprintTx

                    leftoverValue = capNegative . fromLedgerValue $ balance (toLedgerUTxO shelleyBasedEra completeUTxO) (toLedgerTx partialTx ^. bodyTxL)

                    capNegative =
                      fromList . map (second (max 0)) . IsList.toList

                    changeOutput = toLedgerTxOut $ TxOut addr leftoverValue TxOutDatumNone ReferenceScriptNone
                 in toLedgerTx partialTx
                      & bodyTxL . outputsTxBodyL
                        .~ StrictSeq.fromList [depositOutput, changeOutput]
  pure $
    fromLedgerTx $
      blueprint
        & bodyTxL . vldtTxBodyL .~ ValidityInterval{invalidBefore = SNothing, invalidHereafter = SJust upperSlot}
        & addMetadata (mkHydraHeadV2TxName "DepositTx") blueprintTx
 where
  CommitBlueprintTx{lookupUTxO, blueprintTx} = commitBlueprintTx

mkDepositOutput ::
  NetworkId ->
  PolicyId ->
  CommittedUTxO ->
  DepositDeadline ->
  TxOut ctx
mkDepositOutput networkId headId depositUTxO (DepositDeadline deadline) =
  TxOut
    (depositAddress networkId)
    depositValue
    depositDatum
    ReferenceScriptNone
 where
  depositValue = UTxO.totalValue $ committedUTxO depositUTxO

  deposits = serializedCommits depositUTxO

  depositPlutusDatum = Deposit.datum (toPlutusCurrencySymbol headId, posixFromUTCTime deadline, deposits)

  depositDatum = mkTxOutDatumInline depositPlutusDatum

constructDepositUTxO :: TxId -> [TxOut CtxTx] -> UTxO
constructDepositUTxO txid outputs =
  UTxO.fromList $ (\(txOut, n) -> (TxIn txid (TxIx n), toCtxUTxOTxOut txOut)) <$> zip outputs [0 .. fromIntegral (length outputs)]

depositAddress :: IsShelleyBasedEra era => NetworkId -> Api.AddressInEra era
depositAddress networkId = mkScriptAddress networkId depositValidatorScript

-- * Observation

data DepositObservation = DepositObservation
  { headId :: HeadId
  , depositTxId :: TxId
  , deposited :: UTxO
  , created :: SlotNo
  , deadline :: UTCTime
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Observe a deposit transaction by its shape: the deposit output and its
-- datum alone. Nothing here tells a deposit from a head transaction that
-- happens to produce such an output first (a fanout can), so when classifying
-- arbitrary chain transactions use 'Hydra.Tx.Observe.observeHeadTx', which
-- tries the head observers first and skips this one for any transaction
-- spending a head output.
observeDepositTx ::
  forall era.
  Exp.IsEra era =>
  NetworkId ->
  Api.Tx era ->
  Maybe DepositObservation
observeDepositTx networkId tx = Exp.obtainCommonConstraints (Exp.useEra @era) $ do
  (TxIn depositTxId depositIx, depositOut) <- findTxOutByAddress (depositAddress networkId) tx
  -- A deposit is identified by its transaction id alone, which only works
  -- because it is that transaction's first output: 'depositTx' builds it there,
  -- 'recoverTx' spends @TxIn depositTxId (TxIx 0)@, and the increment validator
  -- requires it. Observing one at any other index would let parties sign a
  -- snapshot committing a deposit that can then neither be claimed nor
  -- recovered.
  guard $ depositIx == TxIx 0
  (headId, deposited, deadline) <- observeDepositTxOut network (toCtxUTxOTxOut depositOut)
  created <- strictMaybeToMaybe $ invalidHereafter $ toLedgerTx tx ^. bodyTxL . vldtTxBodyL
  pure
    DepositObservation
      { headId
      , depositTxId
      , deposited
      , created
      , deadline = posixToUTCTime deadline
      }
 where
  network = toShelleyNetwork networkId

-- | Decode head id, deposited UTxO and deadline from a deposit output's datum.
-- Does NOT check the datum against the output's value; 'observeDepositTxOut'
-- adds that guard.
decodeDepositDatum :: Network -> Api.TxOut CtxUTxO era -> Maybe (HeadId, UTxO, POSIXTime)
decodeDepositDatum network (Api.TxOut _ _ datum _) = do
  Api.TxOutDatumInline _ dat <- pure datum
  (headCurrencySymbol, deadline, onChainDeposits) <- fromScriptData dat
  headId <- currencySymbolToHeadId headCurrencySymbol
  -- Fully evaluate the decoded UTxO. Everywhere else a 'UTxO' enters the node
  -- ('FromJSON', 'FromCBOR') it is forced on arrival, and downstream code such
  -- as 'applyTxTo' relies on that. This decode from plutus 'Data' is the
  -- one entry point those instances do not cover. The round-trip check in
  -- 'deserializeRoundTripping' currently forces the entries as a side effect,
  -- but we force them explicitly so the guarantee does not depend on it.
  depositedUTxO <- forceUTxO . UTxO.fromList <$> traverse (deserializeRoundTripping network) onChainDeposits
  -- 'UTxO.fromList' is keyed by 'TxIn', so commits repeating an input collapse
  -- into one entry. Each such commit round-trips fine on its own, but the
  -- validators hash the datum's list as it stands, two copies of the same
  -- bytes, so nothing derived from this UTxO could ever match. Such a deposit
  -- is neither claimable nor recoverable, so refuse to decode it.
  guard $ length onChainDeposits == UTxO.size depositedUTxO
  pure (headId, depositedUTxO, deadline)

observeDepositTxOut :: Network -> Api.TxOut CtxUTxO era -> Maybe (HeadId, UTxO, POSIXTime)
observeDepositTxOut network depositOut@(Api.TxOut _ value _ _) = do
  (headId, deposited, deadline) <- decodeDepositDatum network depositOut
  -- The deposit output must hold exactly the value recorded in the datum: the
  -- increment redeemer of the head validator requires an exact balance, and a
  -- surplus could never be fanned out. A deposit whose output was topped up to
  -- min ADA (its inline datum makes it need more than the deposited outputs
  -- themselves) is therefore ignored here. The node refuses to draft such a
  -- deposit in the first place, see 'rejectUnobservableDeposit' in hydra-node.
  guard $ txOutValueToValue value == UTxO.totalValue deposited
  pure (headId, deposited, deadline)

-- The validators hash the datum's 'preSerializedOutput' bytes as they stand,
-- while the off-chain representation cannot express everything those bytes can:
-- 'fromPlutusTxOut' drops a reference script, for instance. A deposit whose
-- commits do not survive the round trip would still be observed and committed by
-- a snapshot, but every hash recomputed from the off-chain UTxO would differ from
-- the datum's — leaving it neither claimable by an increment nor recoverable,
-- since 'recoverTx' rebuilds its outputs through the same lossy path. Refuse to
-- observe such a deposit; the funds stay recoverable by a transaction that
-- reproduces the original outputs exactly.
deserializeRoundTripping :: Network -> Commit.Commit -> Maybe (TxIn, TxOut CtxUTxO)
deserializeRoundTripping network commit = do
  (i, o) <- Commit.deserializeCommit network commit
  guard $ Commit.serializeCommit (i, o) == Just commit
  pure (i, o)
