{-# OPTIONS_GHC -Wno-orphans #-}

module Hydra.ChainObserverSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Api qualified as Api
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api qualified as Ledger
import Control.Tracer.JSON (nullTracer)
import Hydra.Cardano.Api (utxoFromTx)
import Hydra.Cardano.Api qualified as Cardano
import Hydra.Chain.Direct.State (HasKnownUTxO (getKnownUTxO))
import Hydra.ChainObserver.NodeClient (BlockObservations (..), ChainObservation (..), ObserverState (..), observeAll, observeBlock, observeTx)
import Hydra.ChainObserver.VersionRegistry (KnownVersion (..), loadKnownVersions)
import Hydra.Contract (HydraScriptCatalogue (..), hydraScriptCatalogue)
import Hydra.Ledger.Cardano (BlockTransactions (..))
import Hydra.NetworkVersions (hydraNodeVersion)
import Hydra.Tx.Observe (HeadObservation (..))
import Test.Aeson.GenericSpecs (
  Settings (..),
  defaultSettings,
  roundtripAndGoldenADTSpecsWithSettings,
  roundtripAndGoldenSpecsWithSettings,
 )
import Test.Hydra.Chain.Direct.State (genChainStateWithTx)
import Test.Hydra.Chain.Direct.State qualified as Transition
import Test.Hydra.Ledger.Cardano (genSequenceOfSimplePaymentTransactions)
import Test.Hydra.Tx.Fixture (testNetworkId)
import Test.QuickCheck (Property, counterexample, forAll, forAllBlind, generate, property, withMaxSuccess, (=/=), (===))
import Test.QuickCheck.Property (checkCoverage)

instance Arbitrary ChainObservation where
  arbitrary = genericArbitrary
  shrink = genericShrink

spec :: Spec
spec =
  parallel $ do
    -- NOTE: Detect regressions in interface to hydra-explorer
    let settings = defaultSettings{sampleSize = 1}
    roundtripAndGoldenSpecsWithSettings settings $ Proxy @ChainObservation
    roundtripAndGoldenADTSpecsWithSettings settings $ Proxy @(MinimumSized HeadObservation)

    prop "All valid transitions for all possible states can be observed." prop_allValidTransitionsObserved

    around_ onlyNightly $
      prop "All valid transitions for all possible states can be observed. (deep) @nightly" $
        withMaxSuccess nightlyRuns prop_allValidTransitionsObserved

    it "observes a Conway Head closing in either era" $ do
      (_, _, inputs, tx, _) <- generate $ Transition.genCloseTx 1
      upgraded <- either (failure . show) pure $ Ledger.upgradeTx @Ledger.DijkstraEra $ Cardano.toLedgerTx tx
      let close = Cardano.fromLedgerTx @Api.DijkstraEra upgraded
          HydraScriptCatalogue{headScriptHash, depositScriptHash} = hydraScriptCatalogue
          version = KnownVersion hydraNodeVersion headScriptHash (Just depositScriptHash)
          point = Cardano.ChainPoint 2 "1111111111111111111111111111111111111111111111111111111111111111"
          previous = Cardano.ChainPoint 1 "0000000000000000000000000000000000000000000000000000000000000000"
          report [(Just v, ChainObservation at height Close{})] =
            (v, at, height) `shouldBe` (hydraNodeVersion, point, 1)
          report other = failure $ "Unexpected observations: " <> show other
          beforeClose = ObservingConway inputs
          observeClose = observeBlock nullTracer [version] testNetworkId report point 1
      ObservingConway conway <- observeClose beforeClose (ConwayTransactions [tx])
      conway `shouldBe` utxoFromTx tx
      ObservingDijkstra outputs <- observeClose beforeClose (DijkstraTransactions [close])
      UTxO.resolveTxIn (Cardano.mkTxIn close 0) outputs `shouldSatisfy` isJust
      outputs `shouldBe` utxoFromTx close

      -- An empty Dijkstra block can be rolled back before the Conway Close.
      acrossFork <- observeBlock nullTracer [version] testNetworkId (const $ pure ()) previous 0 beforeClose (DijkstraTransactions [])
      ObservingConway resumed <- observeClose acrossFork (ConwayTransactions [tx])
      resumed `shouldBe` conway

    prop "Updates UTxO state given transaction part of Head lifecycle" $
      forAllBlind genChainStateWithTx $ \(_ctx, st, additionalUTxO, tx, _transition) ->
        let utxo = getKnownUTxO st <> additionalUTxO
            (utxo', _, _) = observeTx testNetworkId utxo tx
         in utxo' =/= utxo

    prop "Does not updates UTxO state given transactions outside of Head lifecycle" $
      forAll genSequenceOfSimplePaymentTransactions $ \(utxo, txs) ->
        let BlockObservations{adjustedUTxO} = observeAll loadKnownVersions testNetworkId utxo txs
         in adjustedUTxO === utxo

-- | For every head-lifecycle state, 'observeTx' observes the matching transition.
prop_allValidTransitionsObserved :: Property
prop_allValidTransitionsObserved =
  checkCoverage $
    forAllBlind genChainStateWithTx $ \(_ctx, st, additionalUTxO, tx, transition) ->
      genericCoverTable [transition] $
        counterexample (show transition) $
          let utxo = getKnownUTxO st <> utxoFromTx tx <> additionalUTxO
              (_, mObservation, _) = observeTx testNetworkId utxo tx
           in case mObservation of
                Just (Init{}) -> transition === Transition.Init
                Just (Deposit{}) -> transition === Transition.Deposit
                Just (Recover{}) -> transition === Transition.Recover
                Just (Increment{}) -> transition === Transition.Increment
                Just (Decrement{}) -> transition === Transition.Decrement
                Just (Close{}) -> transition === Transition.Close
                Just (Contest{}) -> transition === Transition.Contest
                Just (PartialFanout{}) -> transition === Transition.PartialFanout
                Just (Fanout{}) -> transition === Transition.Fanout
                Just (FinalPartialFanout{}) -> transition === Transition.FinalPartialFanout
                Just NoHeadTx -> property False
                Nothing -> property False
