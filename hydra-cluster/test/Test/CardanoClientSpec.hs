module Test.CardanoClientSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import CardanoClient (QueryPoint (..), buildAddress)
import CardanoClient qualified as Client
import CardanoNode (
  CardanoNodeArgs (nodeConfigFile, nodeDijkstraGenesisFile, nodePort),
  cliQueryProtocolParameters,
  runBackend,
  setupCardanoDevnet,
  withCardanoNode,
  withCardanoNodeDevnet,
 )
import Control.Tracer.JSON (showLogsOnFailure)
import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.Secret (withSecret)
import Data.Set qualified as Set
import Hydra.Cardano.Api (GenesisParameters (..), InAnyShelleyBasedEra (..), ShelleyBasedEra (..))
import Hydra.Cardano.Api qualified as Api
import Hydra.Chain.Backend (BuiltTransaction (..), ChainBackend (..), buildTransactionWithBodyAndChange)
import Hydra.Cluster.Fixture (Actor (Faucet))
import Hydra.Cluster.Util (keysFor)
import Hydra.Ledger.Cardano.Evaluate (estimateMinFeeWith, evaluateTxWith, usedExecutionUnits)
import Hydra.Options (ChainBackendOptions (..), DirectOptions (..))
import Hydra.Tx.HeadParameters (HeadParameters (parties))
import Hydra.Tx.Init (initTxBody)
import Hydra.Utils (readJsonFileThrow)
import System.FilePath ((</>))
import Test.EndToEndSpec (withClusterTempDir)
import Test.Hydra.Tx.Fixture qualified as Fixture

spec :: Spec
spec =
  around (showLogsOnFailure "CardanoClientSpec") $ do
    it "queryGenesisParameters works as expected" $ \tracer ->
      failAfter 60 $
        withClusterTempDir $ \tmpDir -> do
          -- This uses the hydra-cluster/config/devnet and updates the
          -- systemStart to some current time making it the perfect target to
          -- test against.
          withCardanoNodeDevnet tracer tmpDir $ \_ directOpts -> do
            GenesisParameters{protocolParamSystemStart = queriedSystemStart} <-
              runBackend (Direct directOpts) queryGenesisParameters

            let parseSystemStart =
                  Aeson.withObject "GenesisShelley" $ \o -> o .: "systemStart"
            expectedSystemStart <- readJsonFileThrow parseSystemStart $ tmpDir </> "genesis-shelley.json"

            queriedSystemStart `shouldBe` expectedSystemStart

    it "keeps Conway parameters and faucet outputs intact" $ \tracer ->
      failAfter 60 $
        withClusterTempDir $ \tmpDir ->
          withCardanoNodeDevnet tracer tmpDir $ \_ DirectOptions{networkId, nodeSocket} -> do
            let client = Client.localNodeConnectInfo networkId nodeSocket
            point <- QueryAt <$> Client.queryTip client
            expected <- cliQueryProtocolParameters nodeSocket networkId
            params <- Client.queryProtocolParameters client point
            Aeson.fromJSON expected `shouldBe` Aeson.Success params

            (vk, _) <- keysFor Faucet
            outputs <- Client.queryUTxOFor client point vk
            UTxO.size outputs `shouldBe` 1
            Client.queryUTxOByTxIn client QueryTip (toList $ UTxO.inputSet outputs) `shouldReturn` outputs

    it "reads Conway history and submits an Init after the Dijkstra hard fork" $ \tracer ->
      failAfter 60 $
        withClusterTempDir $ \tmpDir -> do
          args <- setupCardanoDevnet tmpDir
          let configFile = tmpDir </> nodeConfigFile args
          config <- readJsonFileThrow (Aeson.withObject "node config" pure) configFile
          Aeson.encodeFile configFile $ KeyMap.insert "TestDijkstraHardForkAtEpoch" (Aeson.Number 1) config
          expectedLimit <- readJsonFileThrow parseMaxRefScriptSizePerTx $ tmpDir </> nodeDijkstraGenesisFile args
          withCardanoNode tracer tmpDir args{nodePort = Just 0} (const $ checkDijkstraQueries expectedLimit)

parseMaxRefScriptSizePerTx :: Aeson.Value -> Parser Word32
parseMaxRefScriptSizePerTx = Aeson.withObject "Dijkstra protocol parameters" (.: "maxRefScriptSizePerTx")

checkDijkstraQueries :: Word32 -> DirectOptions -> Expectation
checkDijkstraQueries expectedLimit DirectOptions{networkId, nodeSocket} = do
  let client = Client.localNodeConnectInfo networkId nodeSocket
  (vk, sk) <- keysFor Faucet
  let address = buildAddress vk networkId
  let byAddress = Api.QueryUTxOByAddress $ Set.singleton $ Api.AddressShelley address
  waitForDijkstra client
  InAnyShelleyBasedEra ShelleyBasedEraDijkstra (Api.LedgerProtocolParameters params) <- Client.queryL1ProtocolParameters client QueryTip
  parseEither parseMaxRefScriptSizePerTx (toJSON params) `shouldBe` Right expectedLimit

  InAnyShelleyBasedEra ShelleyBasedEraDijkstra outputs <- Client.queryL1UTxO client QueryTip byAddress
  UTxO.size outputs `shouldBe` 1
  let inputs = UTxO.inputSet outputs
  InAnyShelleyBasedEra ShelleyBasedEraDijkstra byInput <- Client.queryL1UTxO client QueryTip (Api.QueryUTxOByTxIn inputs)
  byInput `shouldBe` outputs

  let requiresConway = (== Client.QueryRequiresConwayException (Api.AnyCardanoEra Api.DijkstraEra))
  Client.queryProtocolParameters client QueryTip `shouldThrow` requiresConway
  Client.queryUTxO client QueryTip [address] `shouldThrow` requiresConway
  Client.queryUTxOByTxIn client QueryTip (toList inputs) `shouldThrow` requiresConway

  let genesis = QueryAt Api.ChainPointAtGenesis
  InAnyShelleyBasedEra ShelleyBasedEraConway _ <- Client.queryL1ProtocolParameters client genesis
  previous <- Client.queryUTxO client genesis [address]
  UTxO.inputSet previous `shouldBe` inputs

  -- Use the faucet's only output as both seed and collateral.
  [seed] <- pure $ toList inputs
  systemStart <- Client.querySystemStart client QueryTip
  history <- Client.queryEraHistory client QueryTip
  let changeAddress = Api.shelleyAddressInEra ShelleyBasedEraDijkstra address
      headParams = Fixture.testHeadParameters{parties = [Fixture.alice]}
      body =
        initTxBody networkId params seed [Fixture.deriveOnChainId Fixture.alice] headParams
          & Exp.setTxInsCollateral [seed]
  BuiltTransaction{builtTransaction, changeUTxO} <-
    either (failure . show) pure $
      buildTransactionWithBodyAndChange params systemStart history mempty changeAddress body outputs
  let signed = withSecret sk (`Api.signTx` builtTransaction)
      epochInfo = Api.unLedgerEpochInfo $ Api.toLedgerEpochInfo history
  report <- either (failure . show) pure $ evaluateTxWith systemStart epochInfo params signed outputs
  report `shouldSatisfy` all isRight
  Api.executionSteps (usedExecutionUnits report) `shouldSatisfy` (> 0)
  let estimate = estimateMinFeeWith params outputs signed
  estimate report `shouldSatisfy` (> estimate mempty)
  UTxO.size changeUTxO `shouldBe` 1
  Client.submitTransaction client signed
  let queryChange = Api.QueryUTxOByTxIn $ UTxO.inputSet changeUTxO
      waitForChange = do
        InAnyShelleyBasedEra ShelleyBasedEraDijkstra confirmed <- Client.queryL1UTxO client QueryTip queryChange
        if UTxO.null confirmed then threadDelay 0.1 >> waitForChange else pure confirmed
  waitForChange `shouldReturn` changeUTxO

waitForDijkstra :: Api.LocalNodeConnectInfo -> IO ()
waitForDijkstra client = do
  era <- Client.runQuery client QueryTip Api.QueryCurrentEra
  unless (era == Api.AnyCardanoEra Api.DijkstraEra) $ do
    threadDelay 0.1
    waitForDijkstra client
