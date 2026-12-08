{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Test.GeneratorSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import CardanoClient (genesisTxFee)
import Data.Text (unpack)
import Hydra.Cardano.Api (Coin (..), LedgerEra, UTxO, prettyPrintJSON, utxoFromTx)
import Hydra.Chain.ChainState (ChainSlot (ChainSlot))
import Hydra.Cluster.Fixture (Actor (Faucet))
import Hydra.Cluster.Util (keysFor)
import Hydra.Generator (
  ClientDataset (..),
  Dataset (..),
  genClientFunds,
  generateConstantUTxODataset,
  generateLargeUTxODataset,
 )
import Hydra.Ledger (applyTransactions)
import Hydra.Ledger.Cardano (Globals, LedgerEnv, Tx, cardanoLedger, newLedgerEnv)
import Test.Aeson.GenericSpecs (roundtripSpecs)
import Test.Hydra.Node.Fixture (defaultGlobals, defaultPParams)
import Test.Hydra.Tx.Gen (genSigningKey)
import Test.QuickCheck (
  Positive (Positive),
  Property,
  choose,
  counterexample,
  forAll,
  idempotentIOProperty,
 )

spec :: Spec
spec = parallel $ do
  roundtripSpecs (Proxy @Dataset)
  prop "generates a Dataset that keeps UTXO constant" prop_keepsUTxOConstant
  prop "generates a Plateau Dataset that reaches and holds the target UTxO size" prop_plateauHoldsTarget
  prop "funds clients without spending the funding transaction's fee" prop_clientFundsLeaveFundingFee

prop_keepsUTxOConstant :: Property
prop_keepsUTxOConstant =
  forAll arbitrary $ \(Positive n) -> do
    idempotentIOProperty $ do
      faucetSk <- snd <$> keysFor Faucet

      let ledgerEnv = newLedgerEnv defaultPParams
      -- XXX: non-exhaustive pattern match
      pure $
        forAll (generateConstantUTxODataset faucetSk 1 n) $
          \Dataset{fundingTransaction, clientDatasets = [ClientDataset{txSequence}]} ->
            let initialUTxO = utxoFromTx fundingTransaction
                finalUTxO = foldl' (apply defaultGlobals ledgerEnv) initialUTxO txSequence
             in length (UTxO.txOutputs finalUTxO) == length (UTxO.txOutputs initialUTxO)
                  & counterexample ("transactions: " <> prettyJSONString txSequence)
                  & counterexample ("utxo: " <> prettyJSONString initialUTxO)
                  & counterexample ("funding tx: " <> prettyJSONString fundingTransaction)

prop_plateauHoldsTarget :: Property
prop_plateauHoldsTarget =
  forAll (choose (10, 50)) $ \target ->
    forAll (choose (1, 20)) $ \holdTxs -> do
      -- Same split arithmetic as the generator: 1-in 10-out, 9 net new
      -- outputs per split.
      let splitSteps = (target - 1 + 8) `div` 9
          nTxs = splitSteps + holdTxs
      idempotentIOProperty $ do
        faucetSk <- snd <$> keysFor Faucet
        let ledgerEnv = newLedgerEnv defaultPParams
        -- XXX: non-exhaustive pattern match
        pure $
          forAll (generateLargeUTxODataset faucetSk 1 nTxs target) $
            \Dataset{fundingTransaction, clientDatasets = [ClientDataset{txSequence}]} ->
              let initialUTxO = utxoFromTx fundingTransaction
                  sizes = length . UTxO.txOutputs <$> scanl (apply defaultGlobals ledgerEnv) initialUTxO txSequence
                  plateau = drop splitSteps sizes
               in (all (>= target) plateau && and (zipWith (==) plateau (drop 1 plateau)))
                    & counterexample ("utxo sizes after each tx: " <> show sizes)
                    & counterexample ("expected plateau of at least: " <> show target)

-- | The funding transaction pays the clients and its fee out of the available
-- funds, so the clients' total must leave room for that fee. Up to 100 ADA per
-- client is often below the per-client floor, where every client gets the
-- largest share allowed.
prop_clientFundsLeaveFundingFee :: Property
prop_clientFundsLeaveFundingFee =
  forAll (choose (1, 5)) $ \nClients ->
    forAll (choose (1, 20)) $ \nTxs ->
      forAll (choose (3_000_000 * toInteger nClients, 100_000_000 * toInteger nClients)) $ \availableFunds ->
        forAll (replicateM nClients genSigningKey) $ \paymentKeys ->
          forAll (genClientFunds paymentKeys availableFunds nTxs) $ \clientFunds ->
            let Coin fee = genesisTxFee
                total = sum [amount | (_, Coin amount) <- clientFunds]
             in total + fee <= availableFunds
                  & counterexample ("client funds: " <> show (snd <$> clientFunds))
                  & counterexample ("available: " <> show availableFunds <> ", funding fee: " <> show fee)

apply :: Globals -> LedgerEnv LedgerEra -> UTxO -> Tx -> UTxO
apply globals ledgerEnv utxo tx =
  case applyTransactions (cardanoLedger globals ledgerEnv) (ChainSlot 0) utxo [tx] of
    Left err -> error $ "invalid generated data set" <> show err
    Right finalUTxO -> finalUTxO

prettyJSONString :: ToJSON a => a -> String
prettyJSONString = unpack . decodeUtf8 . prettyPrintJSON
