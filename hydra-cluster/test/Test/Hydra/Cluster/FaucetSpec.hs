{-# LANGUAGE DuplicateRecordFields #-}

module Test.Hydra.Cluster.FaucetSpec where

import Cardano.Api.Experimental.Tx qualified as Exp
import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import CardanoNode (EndToEndLog (..), runBackend, withCardanoNodeDevnet)
import Control.Concurrent.Async (replicateConcurrently)
import Control.Tracer.JSON (Tracer, showLogsOnFailure)
import Hydra.Cardano.Api (Coin (..), lovelaceToValue, selectLovelace)
import Hydra.Cardano.Api qualified as Api
import Hydra.Chain.Backend (BuildTransactionError (..), ChainBackend (..))
import Hydra.Chain.CardanoClient (QueryPoint (..))
import Hydra.Cluster.Faucet (FaucetException (..), FaucetLog, publishHydraScriptsAs, returnFundsToFaucet, seedFromFaucet, seedFromFaucetWithMinting)
import Hydra.Cluster.Fixture (Actor (..))
import Hydra.Cluster.Util (keysFor)
import Hydra.Contract.Dummy (dummyMintingScript, dummyValidatorScript)
import Hydra.Options (ChainBackendOptions (..))
import Test.Hydra.Tx.Gen (genVerificationKey)
import Test.QuickCheck (choose, elements, forAll, generate, withMaxSuccess)

setupDevnet :: ((Tracer IO FaucetLog, ChainBackendOptions) -> IO a) -> IO a
setupDevnet action =
  failAfter 30 $
    showLogsOnFailure "FaucetSpec" $ \tracer ->
      withTempDir "hydra-cluster" $ \tmpDir ->
        withCardanoNodeDevnet (contramap FromCardanoNode tracer) tmpDir $ \_ directOpts ->
          action (contramap FromFaucet tracer, Direct directOpts)

spec :: Spec
spec =
  around setupDevnet $ do
    describe "seedFromFaucet" $ do
      it "should work concurrently when called multiple times with the same amount of lovelace" $ \(tracer, opts) -> do
        utxos <- replicateConcurrently 10 $ do
          vk <- generate genVerificationKey
          seedFromFaucet opts vk (lovelaceToValue 1_000_000) tracer
        -- 10 unique outputs
        UTxO.size (fold utxos) `shouldBe` 10

      it "sweeps small faucet outputs into the change" $ \(tracer, opts) -> do
        (faucetVk, _) <- keysFor Faucet
        -- Litter the faucet with outputs below the amount asked for next; on a
        -- long-lived network these accumulate from 'returnFundsToFaucet' and
        -- would otherwise never be spent again.
        forM_ [Alice, Bob, Carol] $ \actor -> do
          (vk, _) <- keysFor actor
          void $ seedFromFaucet opts vk (lovelaceToValue 2_000_000) tracer
          returnFundsToFaucet tracer opts actor
        littered <- runBackend opts $ queryUTxOFor QueryTip faucetVk
        vk <- generate genVerificationKey
        void $ seedFromFaucet opts vk (lovelaceToValue 5_000_000) tracer
        swept <- runBackend opts $ queryUTxOFor QueryTip faucetVk
        UTxO.size swept `shouldSatisfy` (< UTxO.size littered)

    describe "seedFromFaucetWithMinting" $ do
      it "omits collateral when no native assets are minted" $ \(tracer, opts) -> do
        vk <- generate genVerificationKey
        let value = lovelaceToValue 2_000_000
        utxo <- seedFromFaucetWithMinting opts vk value tracer (Just dummyMintingScript)
        UTxO.totalValue utxo `shouldBe` value

      it "evaluates the supplied script as the minting witness" $ \(tracer, opts) -> do
        vk <- generate genVerificationKey
        -- This script only accepts spending, so minting must fail evaluation
        -- rather than fail to find the supplied policy in the witnesses.
        let asset = Api.AssetId (Api.scriptPolicyId $ Api.PlutusScript dummyValidatorScript) (Api.UnsafeAssetName "test")
        let value = lovelaceToValue 2_000_000 <> fromList [(asset, Api.Quantity 1)]
        seedFromFaucetWithMinting opts vk value tracer (Just dummyValidatorScript) `shouldThrow` \case
          FaucetFailedToBuildTx{reason = BuildTransactionBalanceError (Exp.TxBodyScriptExecutionError [(_, Api.ScriptErrorEvaluationFailed _)])} -> True
          _ -> False

    describe "returnFundsToFaucet" $ do
      it "does nothing if nothing to return" $ \(tracer, opts) -> do
        returnFundsToFaucet tracer opts Alice

      it "seedFromFaucet and returnFundsToFaucet should work together" $ \(tracer, opts) -> do
        withMaxSuccess 10 $
          forAll (Coin <$> choose (1000000, 10000000000)) $ \coin ->
            forAll (elements [Alice, Bob, Carol]) $ \actor -> do
              (vk, _) <- keysFor actor
              (faucetVk, _) <- keysFor Faucet
              initialFaucetFunds <- runBackend opts $ queryUTxOFor QueryTip faucetVk
              void $ seedFromFaucet opts vk (lovelaceToValue coin) tracer
              returnFundsToFaucet tracer opts actor
              remaining <- runBackend opts $ queryUTxOFor QueryTip vk
              finalFaucetFunds <- runBackend opts $ queryUTxOFor QueryTip faucetVk
              UTxO.totalValue remaining `shouldBe` mempty

              -- check the faucet has at most one utxo extra in the end; the
              -- seeding sweeps previously returned outputs into its change
              UTxO.size finalFaucetFunds `shouldSatisfy` (<= UTxO.size initialFaucetFunds + 1)

              let initialFaucetValue = selectLovelace (UTxO.totalValue initialFaucetFunds)
              let finalFaucetValue = selectLovelace (UTxO.totalValue finalFaucetFunds)
              let difference = initialFaucetValue - finalFaucetValue
              -- difference between starting faucet amount and final one should
              -- just be the amount of paid fees
              difference `shouldSatisfy` (< 400_000)

    describe "publishHydraScriptsAs" $ do
      it "squash the UTxO to get a suitable output" $ \(tracer, opts) -> do
        -- NOTE: Note use 'Faucet' as this has a very big initial amount
        (vk, _) <- keysFor Alice
        -- NOTE: 88 ADA is just enough to pay for reference scripts deposits.
        forM_ [1_000_000, 2_000_000, 88_000_000] $ \c -> seedFromFaucet opts vk (lovelaceToValue c) tracer

        void $ publishHydraScriptsAs opts Alice

        -- it squashed the UTxO
        utxoAfter <- runBackend opts $ queryUTxOFor QueryTip vk

        UTxO.size utxoAfter `shouldBe` 1
