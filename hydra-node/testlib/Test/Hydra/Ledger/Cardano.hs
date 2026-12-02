{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Hydra.Ledger.Cardano where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Api.Experimental.Tx qualified as Exp
import Control.Monad (foldM)
import Data.ByteString qualified as BS
import Data.Secret (Secret, mkSecret, withSecret)
import Hydra.Cardano.Api hiding (initialLedgerState, utxoFromTx)
import Hydra.Ledger.Cardano (mkTransferTx)
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Tx (IsTx (..))
import Test.Cardano.Ledger.Babbage.Arbitrary ()
import Test.Cardano.Ledger.Conway.Arbitrary ()
import Test.Hydra.Tx.Fixture (testNetworkId)
import Test.Hydra.Tx.Gen (genKeyPair, genOneUTxOFor)
import Test.QuickCheck (choose, getSize, vectorOf)

-- * Generators

-- | Generates a sequence of simple "transfer" transactions for a single key.
genSequenceOfSimplePaymentTransactions :: Gen (UTxO, [Tx])
genSequenceOfSimplePaymentTransactions = do
  n <- getSize
  numTxs <- choose (1, n)
  genFixedSizeSequenceOfSimplePaymentTransactions numTxs

genFixedSizeSequenceOfSimplePaymentTransactions :: Int -> Gen (UTxO, [Tx])
genFixedSizeSequenceOfSimplePaymentTransactions numTxs = do
  (vk, sk) <- genKeyPair
  utxo <- genOneUTxOFor vk
  (_, txs) <- foldM (go sk) (utxo, []) [1 .. numTxs]
  pure (utxo, reverse txs)

go :: SigningKey PaymentKey -> (UTxO, [Tx]) -> Int -> Gen (UTxO, [Tx])
go sk (utxo, txs) _ = do
  case mkTransferTx testNetworkId utxo (mkSecret sk) (getVerificationKey sk) of
    Left err -> error $ "mkTransferTx failed: " <> err
    Right tx -> pure (utxoFromTx tx, tx : txs)

-- | Create a zero-fee, payment cardano transaction with validity range.
mkRangedTx ::
  (TxIn, TxOut CtxUTxO) ->
  -- | Recipient address and amount.
  (AddressInEra, Value) ->
  -- | Sender's signing key.
  Secret (SigningKey PaymentKey) ->
  (Maybe TxValidityLowerBound, Maybe TxValidityUpperBound) ->
  Either Builder.TransactionConstructionError Tx
mkRangedTx (txin, TxOut owner valueIn datum refScript) (recipient, valueOut) sk (validityLowerBound, validityUpperBound) = do
  tx <- Builder.makeTransaction outputs bodyContent
  pure $ withSecret sk $ \rawSk -> signTx rawSk tx
 where
  bodyContent =
    Exp.defaultTxBodyContent
      & Builder.addKeyInputs [txin]
      & maybe id Exp.setTxValidityLowerBound lower
      & maybe id Exp.setTxValidityUpperBound upper
  lower = case validityLowerBound of
    Just (TxValidityLowerBound slot) -> Just slot
    _ -> Nothing
  upper = case validityUpperBound of
    Just (TxValidityUpperBound slot) -> Just slot
    _ -> Nothing
  outputs =
    TxOut @CtxTx recipient valueOut TxOutDatumNone ReferenceScriptNone
      : [ fromCtxUTxOTxOut $ TxOut owner (valueIn <> negateValue valueOut) datum refScript
        | valueOut /= valueIn
        ]

-- * Orphans

instance Arbitrary (Hash PaymentKey) where
  arbitrary = unsafePaymentKeyHashFromBytes . BS.pack <$> vectorOf 28 arbitrary
