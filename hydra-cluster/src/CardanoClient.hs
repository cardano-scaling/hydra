{-# LANGUAGE DuplicateRecordFields #-}

-- | A cardano-node client used in end-to-end tests and benchmarks.
--
-- This modules contains some more functions besides the re-exported basic
-- querying of hydra-node's 'Hydra.Chain.CardanoClient'.
module CardanoClient (
  module Hydra.Chain.CardanoClient,
  module CardanoClient,
) where

import Hydra.Prelude

import Hydra.Cardano.Api hiding (Block, getVerificationKey)
import Hydra.Chain.Backend (ChainBackend)
import Hydra.Chain.Backend qualified as Backend
import Hydra.Chain.CardanoClient

import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Data.Map qualified as Map
import Data.Secret (Secret, withSecret)
import Hydra.Chain.Blockfrost (runBlockfrostBackend)
import Hydra.Chain.CardanoClient qualified as CardanoClient
import Hydra.Chain.Direct (runDirectBackend)
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Options (ChainBackendOptions (..))
import Hydra.Tx.Crypto (getVerificationKey)
import System.IO.Error (userError)

-- | Run a 'ChainBackend' action given 'ChainBackendOptions'.
runBackend :: ChainBackendOptions -> (forall m. (ChainBackend m, MonadIO m, MonadThrow m, MonadCatch m) => m a) -> IO a
runBackend opts action = case opts of
  Direct directOpts -> runDirectBackend directOpts action
  Blockfrost blockfrostOpts -> runBlockfrostBackend blockfrostOpts action

-- TODO(SN): DRY with Hydra.Cardano.Api

-- | Build an address give a key.
--
-- From <runAddressBuild https://github.com/input-output-hk/cardano-node/blob/master/cardano-cli/src/Cardano/CLI/Shelley/Run/Address.hs#L106>
-- Throws 'CardanoClientException' if the query fails.
buildAddress :: VerificationKey PaymentKey -> NetworkId -> Address ShelleyAddr
buildAddress vKey networkId =
  makeShelleyAddress networkId (PaymentCredentialByKey $ verificationKeyHash vKey) NoStakeAddress

-- | Sign a transaction body with given signing key.
sign :: Secret (SigningKey PaymentKey) -> TxBody -> Tx
sign signingKey body =
  withSecret signingKey $ \rawSk ->
    makeSignedTransaction
      [makeShelleyKeyWitness body (WitnessPaymentKey rawSk)]
      body

-- | Wait until the specified Address has received payments, visible on-chain,
-- for the specified Lovelace amount. Returns the UTxO set containing all payments
-- with the same Lovelace amount at the given Address.
--
-- Note that this function loops indefinitely; therefore, it's recommended to use
-- it with a surrounding timeout mechanism.
waitForPayments ::
  ChainBackendOptions ->
  Coin ->
  Address ShelleyAddr ->
  IO UTxO
waitForPayments opts amount addr =
  go
 where
  go = do
    utxo <- runBackend opts $ Backend.queryUTxO [addr]
    let expectedPayments = selectPayments utxo
    if expectedPayments /= mempty
      then pure $ UTxO expectedPayments
      else threadDelay 1 >> go

  selectPayments (UTxO utxo) =
    Map.filter ((== amount) . selectLovelace . txOutValue) utxo

-- | Wait for transaction outputs with matching lovelace value and addresses of
-- the whole given UTxO
waitForUTxO ::
  ChainBackendOptions ->
  UTxO ->
  IO ()
waitForUTxO opts utxo =
  forM_ (snd <$> UTxO.toList utxo) forEachUTxO
 where
  forEachUTxO :: TxOut CtxUTxO -> IO ()
  forEachUTxO = \case
    TxOut (ShelleyAddressInEra addr@ShelleyAddress{}) value _ _ -> do
      void $
        waitForPayments
          opts
          (selectLovelace value)
          addr
    txOut ->
      throwIO $ userError $ "Unexpected TxOut " <> show txOut

-- | Fee of the transaction built by 'mkGenesisTx', paid out of its initial
-- amount.
genesisTxFee :: Coin
genesisTxFee = 2_000_000

mkGenesisTx ::
  NetworkId ->
  -- | Owner of the 'initialFund'.
  Secret (SigningKey PaymentKey) ->
  -- | Amount of initialFunds
  Coin ->
  -- | Recipients and amounts to pay in this transaction.
  [(VerificationKey PaymentKey, Coin)] ->
  Tx
mkGenesisTx networkId signingKey initialAmount recipients =
  case Builder.makeTransaction (recipientOutputs <> [changeOutput]) body of
    Left err -> error $ "Fail to build genesis transactions: " <> show err
    Right tx -> sign signingKey (getTxBody tx)
 where
  body =
    Exp.defaultTxBodyContent
      & Builder.addKeyInputs [initialInput]
      & Exp.setTxFee genesisTxFee

  initialInput =
    genesisUTxOPseudoTxIn
      networkId
      (unsafeCastHash $ verificationKeyHash $ getVerificationKey signingKey)

  totalSent = foldMap snd recipients

  changeAddr = mkVkAddress networkId (getVerificationKey signingKey)

  changeOutput =
    TxOut
      changeAddr
      (lovelaceToValue $ initialAmount - totalSent - genesisTxFee)
      TxOutDatumNone
      ReferenceScriptNone

  recipientOutputs =
    flip map recipients $ \(vk, ll) ->
      TxOut
        (mkVkAddress networkId vk)
        (lovelaceToValue ll)
        TxOutDatumNone
        ReferenceScriptNone

data RunningNode = RunningNode
  { nodeSocket :: SocketPath
  , networkId :: NetworkId
  , blockTime :: NominalDiffTime
  -- ^ Expected time between blocks (varies a lot on testnets)
  }
  deriving stock (Show, Eq)
