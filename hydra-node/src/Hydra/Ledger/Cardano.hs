module Hydra.Ledger.Cardano (
  module Hydra.Ledger.Cardano,
  module Hydra.Ledger.Cardano.Builder,
  Ledger.ShelleyGenesis (..),
  Ledger.Globals,
  Ledger.LedgerEnv,
  Tx,
) where

import Hydra.Prelude

import Data.Secret (Secret, withSecret)
import Hydra.Cardano.Api hiding (getVerificationKey, initialLedgerState, utxoFromTx)
import Hydra.Ledger.Cardano.Builder
import Hydra.Tx.Crypto (getVerificationKey)

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Address (AccountAddress (..), AccountId (..))
import Cardano.Ledger.Alonzo.Rules (
  FailureDescription (..),
  TagMismatchDescription (FailedUnexpectedly),
 )
import Cardano.Ledger.Alonzo.Tx qualified as Alonzo
import Cardano.Ledger.Api (allInputsTxBodyF, bodyTxL, unWithdrawals, withdrawalsTxBodyL)
import Cardano.Ledger.Api qualified as L1
import Cardano.Ledger.BaseTypes qualified as Ledger
import Cardano.Ledger.Binary qualified as Binary
import Cardano.Ledger.Coin (CompactForm (CompactCoin))
import Cardano.Ledger.Conway (ApplyTxError (ConwayApplyTxError))
import Cardano.Ledger.Conway.Rules (
  ConwayLedgerPredFailure (ConwayUtxowFailure),
  ConwayUtxoPredFailure (UtxosFailure),
  ConwayUtxosPredFailure (ValidationTagMismatch),
  ConwayUtxowPredFailure (UtxoFailure),
 )
import Cardano.Ledger.Conway.State (ConwayAccountState (..))
import Cardano.Ledger.Core qualified as Core
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx))
import Cardano.Ledger.Plutus (debugPlutusUnbounded, defaultPlutusDebugOverrides, pdoExUnitsEnforced)
import Cardano.Ledger.Shelley.API.Mempool qualified as Ledger
import Cardano.Ledger.Shelley.Genesis qualified as Ledger
import Cardano.Ledger.Shelley.LedgerState qualified as Ledger
import Cardano.Ledger.Shelley.Rules qualified as Ledger
import Cardano.Ledger.State (ChainAccountState (..), accountsL, addAccountState)
import Control.Lens ((%~), (.~), (^.))
import Data.Default (def)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Hydra.Cardano.Api qualified as Cardano
import Hydra.Chain.ChainState (ChainSlot (..))
import Hydra.Ledger (Ledger (..), ValidationError (..))
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Tx (IsTx (..))
import Hydra.Tx.Utils (toHeadOutput)

-- * Ledger

-- | Use the cardano-ledger as an in-hydra 'Ledger'.
cardanoLedger :: Ledger.Globals -> Ledger.LedgerEnv LedgerEra -> Ledger Tx
cardanoLedger globals ledgerEnv =
  Ledger{applyTransactions}
 where
  -- NOTE(SN): See full note on 'applyTx' why we only have a single transaction
  -- application here.
  applyTransactions slot = go
   where
    go utxo = \case
      [] -> Right utxo
      (tx : txs) -> do
        utxo' <- applyTx slot utxo tx
        go utxo' txs

  -- TODO(SN): Pre-validate transactions to get less confusing errors on
  -- transactions which are not expected to work on a layer-2
  -- Validate one transaction at a time. Each step starts with a fresh
  -- certificate state, so applying a list matches applying its elements
  -- separately. Only the updated Head UTxO carries over to the next step.
  applyTx slot utxo tx =
    withLedgerState slot utxo tx $ \env' memPoolState ->
      -- Head transactions come from submissions, never from a block.
      case Ledger.applyTxWithFullValidation globals env' memPoolState (UnsafeMkMempoolTx $ toLedgerTx tx) of
        Left err ->
          Left (tx, toValidationError err)
        Right _
          -- A transaction must not produce an output under a name ('TxIn')
          -- that is already in the set. On layer 1 that cannot happen, as a
          -- name derives from the transaction producing it. In a head it can:
          -- the names of deposited outputs are chosen by the depositor
          -- (nothing on-chain ties them to real outputs), so a deposit can
          -- claim a name a transaction then produces. Check the entire Head
          -- here because the colliding output need not be an input.
          --
          -- Checked after cardano-ledger, so a transaction failing there keeps
          -- the ledger's reason: one applied already has all of its outputs
          -- in the set, and should be reported as spending missing inputs.
          | not (null reusedNames) ->
              Left
                ( tx
                , ValidationError $
                    "transaction produces outputs under names already in the UTxO set: "
                      <> show reusedNames
                )
          | any (isNothing . parseUTxOElement @Tx) (outputsOfUTxO @Tx produced) ->
              Left (tx, ValidationError "transaction creates an output that cannot be represented on chain")
          | otherwise ->
              -- Reuse the outputs already checked above. As in 'applyTxTo',
              -- a phase-2 failure only consumes collateral and returns its change.
              Right $ withoutTxInputs tx utxo <> produced
   where
    produced = utxoFromTx tx

    -- One lookup per produced output avoids traversing the head's UTxO set
    -- on every transaction application.
    reusedNames =
      [ txIn
      | (txIn, _) <- UTxO.toList produced
      , isJust (UTxO.resolveTxIn txIn utxo)
      ]

  -- Build the ledger env and mempool state for a single transaction and hand
  -- them to the given continuation.
  withLedgerState (ChainSlot slot) utxo tx cont = cont env' memPoolState
   where
    env' = ledgerEnv{Ledger.ledgerSlotNo = fromIntegral slot}

    -- Conway validation reads spending, reference and collateral inputs.
    -- Missing inputs stay absent so the ledger reports the original error.
    required = Set.map fromLedgerTxIn $ toLedgerTx tx ^. bodyTxL . allInputsTxBodyF
    resolved = UTxO $ Map.restrictKeys (UTxO.unUTxO utxo) required

    memPoolState =
      def
        & Ledger.lsUTxOStateL . Ledger.utxoL .~ UTxO.toShelleyUTxO shelleyBasedEra resolved
        & Ledger.lsCertStateL . Ledger.certDStateL %~ mockCertState

    -- NOTE: Mocked certificate state that simulates any reward accounts for any
    -- withdraw-zero scripts included in the transaction.
    mockCertState =
      accountsL %~ \accounts ->
        foldl'
          (\acc cred -> addAccountState cred ConwayAccountState{casBalance = CompactCoin 0, casDeposit = CompactCoin 0, casStakePoolDelegation = Nothing, casDRepDelegation = Nothing} acc)
          accounts
          withdrawZeroCredentials

    withdrawZeroCredentials =
      toLedgerTx tx ^. bodyTxL . withdrawalsTxBodyL
        & unWithdrawals
        & Map.filter (== Coin 0)
        & Map.keysSet
        & Set.map (unAccountId . aaId)

  -- As we use applyTx we only expect one ledger rule to run and one tx to
  -- fail validation, hence using the heads of non empty lists is fine.
  toValidationError :: ApplyTxError LedgerEra -> ValidationError
  toValidationError (ConwayApplyTxError (e :| _)) = case e of
    (ConwayUtxowFailure (UtxoFailure (UtxosFailure (ValidationTagMismatch _ (FailedUnexpectedly (PlutusFailure msg ctx :| _)))))) ->
      ValidationError $
        "Plutus validation failed: "
          <> msg
          <> "Debug info: "
          <> show (debugPlutusUnbounded (decodeUtf8 ctx) (defaultPlutusDebugOverrides{pdoExUnitsEnforced = True}))
    _ -> ValidationError $ show e

-- * LedgerEnv

-- | Create a new ledger env from given protocol parameters.
newLedgerEnv :: PParams LedgerEra -> Ledger.LedgerEnv LedgerEra
newLedgerEnv protocolParams =
  Ledger.LedgerEnv
    { Ledger.ledgerSlotNo = SlotNo 0
    , -- NOTE: This can probably stay at 0 forever. This is used internally by the
      -- node's mempool to keep track of transaction seen from peers. Transactions
      -- in Hydra do not go through the node's mempool and follow a different
      -- consensus path so this will remain unused.
      Ledger.ledgerIx = minBound
    , -- NOTE: This keeps track of the ledger's treasury and reserve which are
      -- both unused in Hydra. There might be room for interesting features in the
      -- future with these two but for now, we'll consider them empty.
      Ledger.ledgerAccount = ChainAccountState mempty mempty
    , Ledger.ledgerPp = protocolParams
    , Ledger.ledgerEpochNo = Nothing
    }

-- * Conversions and utilities

-- | Simple conversion from a generic slot to a specific local one.
fromChainSlot :: ChainSlot -> SlotNo
fromChainSlot (ChainSlot s) = fromIntegral s

-- | Build a zero-fee transaction which spends the first output owned by given
-- signing key and transfers it in full to given verification key.
mkTransferTx ::
  MonadFail m =>
  NetworkId ->
  UTxO ->
  Secret (SigningKey PaymentKey) ->
  VerificationKey PaymentKey ->
  m Tx
mkTransferTx networkId utxo sender recipient =
  case UTxO.find (isVkTxOut $ getVerificationKey sender) utxo of
    Nothing -> fail "no utxo left to spend"
    Just (txIn, txOut) ->
      case mkSimpleTx (txIn, txOut) (mkVkAddress networkId recipient, txOutValue txOut) sender of
        Left err ->
          fail $ "mkSimpleTx failed: " <> show err
        Right tx ->
          pure tx

-- | Build a zero-fee payment transaction.
mkSimpleTx ::
  (TxIn, TxOut CtxUTxO) ->
  -- | Recipient address and amount.
  (AddressInEra, Value) ->
  -- | Sender's signing key.
  Secret (SigningKey PaymentKey) ->
  Either Builder.TransactionConstructionError Tx
mkSimpleTx (txin, TxOut owner valueIn datum refScript) (recipient, valueOut) sk = do
  tx <- Builder.makeTransaction outs bodyContent
  pure $ withSecret sk $ \rawSk -> signTx rawSk tx
 where
  bodyContent = Exp.defaultTxBodyContent & Builder.addKeyInputs [txin]

  outs =
    TxOut @CtxTx recipient valueOut TxOutDatumNone ReferenceScriptNone
      : [ fromCtxUTxOTxOut $
          TxOut
            owner
            (valueIn <> negateValue valueOut)
            datum
            refScript
        | valueOut /= valueIn
        ]

-- | Utility function to "adjust" a `UTxO` set given a `Tx`
--
--  The inputs from the `Tx` are removed from the internal map of the `UTxO` and
--  the outputs added, correctly indexed by the `TxIn`. This function is useful
--  to manually maintain a `UTxO` set without caring too much about the `Ledger`
--  rules.
adjustUTxO :: Api.Tx era -> UTxO.UTxO era -> UTxO.UTxO era
adjustUTxO tx = replaceOutputs (txIns' tx) (Cardano.utxoFromTx tx)

-- | Apply already indexed outputs without rebuilding the unspent entries.
replaceOutputs :: [TxIn] -> UTxO.UTxO era -> UTxO.UTxO era -> UTxO.UTxO era
replaceOutputs spent produced (UTxO.UTxO previous) =
  UTxO.UTxO (foldr Map.delete previous spent) <> produced

-- | The wallet and persisted chain state can only spend Conway-compatible
-- outputs. Keep their L1 references even when a neighbouring output has an
-- unsupported reference script. Payouts are checked separately as a whole.
compatibleUTxO :: forall era. Exp.IsEra era => UTxO.UTxO era -> UTxO
compatibleUTxO outputs = case Exp.useEra @era of
  Exp.ConwayEra -> outputs
  Exp.DijkstraEra -> forceUTxO $ UTxO.UTxO $ Map.mapMaybe toHeadOutput $ UTxO.unUTxO outputs

-- | The block determines the era of every transaction, including those
-- whose CBOR is valid in both eras.
data BlockTransactions
  = NoTransactions
  | ConwayTransactions [Tx]
  | DijkstraTransactions [Api.Tx Api.DijkstraEra]

l1TxId :: forall era. Exp.IsEra era => Api.Tx era -> TxId
l1TxId tx =
  Exp.obtainCommonConstraints (Exp.useEra @era) $
    fromShelleyTxId $
      Core.txIdTx $
        toLedgerTx tx

upgradeOutput :: TxOut CtxUTxO -> Api.TxOut CtxUTxO Api.DijkstraEra
upgradeOutput = fromLedgerTxOut . Core.upgradeTxOut . toLedgerTxOut

-- | The API uses the four-field Conway envelope. Dijkstra accepts it for
-- valid transactions but omits the validity flag when sending to the mempool.
-- Use the ledger encoder to compare all fields, including the original
-- witnesses and auxiliary data, in the same envelope.
conwayEncoding :: forall era. Exp.IsEra era => Api.Tx era -> ByteString
conwayEncoding tx = case Exp.useEra @era of
  Exp.ConwayEra -> serialiseToCBOR tx
  Exp.DijkstraEra ->
    let signed = toLedgerTx tx
        envelope =
          Alonzo.AlonzoTx
            (signed ^. bodyTxL)
            (signed ^. Core.witsTxL)
            (signed ^. Alonzo.isPhase2ValidTxL)
            (signed ^. Core.auxDataTxL)
     in Binary.serialize' (Core.eraProtVerLow @LedgerEra) $ Alonzo.toCBORForMempoolSubmission envelope

-- | Reinterpret a transaction only when the target decoder accepts it and
-- the signed payload and transaction ID are preserved.
redecodeTx ::
  (Exp.IsEra from, Exp.IsEra to, Api.IsShelleyBasedEra to) =>
  Api.AsType (Api.Tx to) ->
  Api.Tx from ->
  Either Text (Api.Tx to)
redecodeTx target tx = do
  let bytes = conwayEncoding tx
  decoded <- first show $ Api.deserialiseFromCBOR target bytes
  unless (conwayEncoding decoded == bytes && l1TxId decoded == l1TxId tx) $
    Left "Changing the transaction era would invalidate its witnesses"
  pure decoded

asConwayTx :: Api.Tx Api.DijkstraEra -> Either Text Tx
asConwayTx = redecodeTx (Api.AsTx Api.AsConwayEra)

asDijkstraTx :: Tx -> Either Text (Api.Tx Api.DijkstraEra)
asDijkstraTx = redecodeTx (Api.AsTx Api.AsDijkstraEra)

-- | Only unsigned drafts may be upgraded. The upgrade can change the body
-- and its ID, unlike 'asDijkstraTx' for signed transactions.
upgradeDraft :: Tx -> Either Text (Api.Tx Api.DijkstraEra)
upgradeDraft = fmap fromLedgerTx . first show . L1.upgradeTx @L1.DijkstraEra . toLedgerTx

-- | Dijkstra encodes required signers as credentials. Before signing a
-- deposit, restore the original key hashes in the Conway API draft. Require
-- that upgrading the draft reproduces the entire balanced transaction.
asConwayDeposit :: Tx -> Api.Tx Api.DijkstraEra -> Either Text Tx
asConwayDeposit original balanced = do
  let signers = toLedgerTx original ^. bodyTxL . L1.reqSignerHashesTxBodyL
      withoutGuards = toLedgerTx balanced & bodyTxL . L1.guardsTxBodyL .~ mempty
  stripped <- asConwayTx (fromLedgerTx @Api.DijkstraEra withoutGuards)
  let draft = fromLedgerTx $ toLedgerTx stripped & bodyTxL . L1.reqSignerHashesTxBodyL .~ signers
  upgraded <- upgradeDraft draft
  unless (upgraded == balanced) $
    Left "The deposit cannot be represented in Conway without changing its contents"
  void $ asDijkstraTx draft
  pure draft
