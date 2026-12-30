{-# LANGUAGE DuplicateRecordFields #-}

module Test.CardanoClientSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Api qualified as Cardano
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Governance qualified as Gov
import Cardano.Api.Ledger qualified as L
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api (ppGovActionDepositL)
import CardanoClient (QueryPoint (..), buildAddress)
import CardanoClient qualified as Client
import CardanoNode (
  CardanoNodeArgs (nodeConfigFile, nodeConwayGenesisFile, nodeDijkstraGenesisFile, nodeExecutable, nodePort, nodeShelleyGenesisFile),
  cliQueryProtocolParameters,
  runBackend,
  setupCardanoDevnet,
  withCardanoNode,
  withCardanoNodeDevnet,
 )
import Control.Concurrent.STM (readTQueue, writeTQueue)
import Control.Lens ((.~), (^.), (^?))
import Control.Tracer.JSON (nullTracer, showLogsOnFailure)
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Lens (key, _JSON)
import Data.Aeson.Types (Parser, parseEither)
import Data.Default (def)
import Data.Secret (Secret, withSecret)
import Data.Set qualified as Set
import Hydra.Cardano.Api (GenesisParameters (..), InAnyShelleyBasedEra (..), ShelleyBasedEra (..))
import Hydra.Cardano.Api qualified as Api
import Hydra.Chain (ChainEvent (..), OnChainTx (..), initHistory)
import Hydra.Chain.Backend (BuiltTransaction (..), ChainBackend (..), buildTransactionWithBody, buildTransactionWithBodyAndChange)
import Hydra.Chain.Cardano (loadChainContext, mkTinyWallet)
import Hydra.Chain.Direct (runDirectBackend, withDirectChain)
import Hydra.Chain.Direct.State (ChainStateAt (..), initialChainState)
import Hydra.Chain.Direct.TimeHandle (slotFromUTCTimeWith, slotToUTCTimeWith)
import Hydra.Chain.Direct.Wallet qualified as Wallet
import Hydra.Cluster.Faucet (publishHydraScriptsAs, seedFromFaucet, seedManyFromFaucet)
import Hydra.Cluster.Fixture (Actor (Alice, Bob, Carol, Faucet))
import Hydra.Cluster.Scenarios (headIsOpenWith, submitViaApi)
import Hydra.Cluster.Util (activationDelayFor, chainConfigFor, chainConfigFor', keysFor, mkTestTiming)
import Hydra.Contract (headScriptSize, hydraScriptCatalogue)
import Hydra.Contract.HeadTokens qualified as HeadTokens
import Hydra.Ledger.Cardano (compatibleUTxO, mkTransferTx)
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Ledger.Cardano.Evaluate (estimateMinFeeWith, evaluateTxWith, usedExecutionUnits)
import Hydra.Options (CardanoChainConfig (hydraScriptsTxId, startChainFrom), ChainBackendOptions (..), ChainConfig (Cardano), DirectOptions (..))
import Hydra.Tx (txId)
import Hydra.Tx.Close (OpenThreadOutput (..), closeTx)
import Hydra.Tx.ContestationPeriod qualified as ContestationPeriod
import Hydra.Tx.DepositPeriod qualified as DepositPeriod
import Hydra.Tx.Fanout (fanoutTx)
import Hydra.Tx.HeadId (HeadId, mkHeadId)
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.Init (initTxBody)
import Hydra.Tx.Observe qualified as Observe
import Hydra.Tx.Party (partyToChain)
import Hydra.Tx.ScriptRegistry (registryUTxO)
import Hydra.Tx.Snapshot (ConfirmedSnapshot (InitialSnapshot), SnapshotNumber)
import Hydra.Tx.Utils (IncrementalAction (NoThing), toHeadOutput, verificationKeyToOnChainId)
import Hydra.Utils (readJsonFileThrow)
import HydraNode (
  HydraClient,
  allocateHydraNodePortsFor,
  getSnapshotConfirmed,
  input,
  output,
  prepareHydraNode,
  requestCommitTx,
  send,
  waitFor,
  waitForNodesSynced,
  waitForSnapshotUTxO,
  waitMatch,
  withPreparedHydraNode,
  withSoloHydraNode,
 )
import System.Environment (getEnv)
import System.FilePath ((</>))
import Test.ChainObserverSpec (ChainObserverHandle, chainObserverSees, withChainObserver, writeCurrentScriptHashes)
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

    it "uses Conway reference scripts to open, close and fan out a Head on Dijkstra" $ \tracer ->
      failAfter 60 $
        withClusterTempDir $ \tmpDir -> do
          args <- setupForkDevnet tmpDir
          -- Put just the last byte of the Head script in the second price tier.
          let genesisFile = tmpDir </> nodeDijkstraGenesisFile args
          genesis <- readJsonFileThrow (Aeson.withObject "Dijkstra genesis" pure) genesisFile
          Aeson.encodeFile genesisFile $
            KeyMap.insert "refScriptCostStride" (toJSON $ headScriptSize hydraScriptCatalogue - 1) $
              KeyMap.insert "refScriptCostMultiplier" (Aeson.Number 2) genesis
          expectedLimit <- readJsonFileThrow parseMaxRefScriptSizePerTx genesisFile
          hashes <- writeCurrentScriptHashes tmpDir
          withCardanoNode tracer tmpDir args $ \blockTime opts -> do
            scriptIds <- publishHydraScriptsAs (Direct opts) Faucet
            chainConfig@(Cardano cfg) <-
              chainConfigFor' Faucet tmpDir (Direct opts) scriptIds [] Fixture.cperiod Fixture.dperiod (activationDelayFor Fixture.dperiod)
            withSoloHydraNode nullTracer blockTime chainConfig tmpDir 1 Fixture.aliceSk [] $ \node ->
              withChainObserver opts hashes (checkDijkstraLifecycle expectedLimit opts cfg node)

    it "confirms payments across the fork and decommits from a new Dijkstra Head without restarting hydra-node" $ \tracer ->
      failAfter 90 $
        withClusterTempDir $ \tmpDir -> do
          (args, stake) <- setupGovernanceDevnet tmpDir
          withCardanoNode tracer tmpDir args $ \blockTime opts@DirectOptions{networkId, nodeSocket} -> do
            scriptIds <- publishHydraScriptsAs (Direct opts) Faucet
            (vk, sk) <- keysFor Alice
            [firstFunds, secondFunds] <-
              seedManyFromFaucet (Direct opts) [(vk, Api.lovelaceToValue 50_000_000), (vk, Api.lovelaceToValue 25_000_000)] nullTracer
            cfg <- chainConfigFor Faucet tmpDir (Direct opts) scriptIds [] (mkTestTiming blockTime)
            withSoloHydraNode nullTracer blockTime cfg tmpDir 1 Fixture.aliceSk [] $ \node -> do
              firstHead <- openHead node
              depositFunds node firstHead sk firstFunds
              let client = Client.localNodeConnectInfo networkId nodeSocket
                  pay :: SnapshotNumber -> Actor -> Actor -> Api.UTxO -> IO Api.UTxO
                  pay number sender recipient inputs = do
                    (_, senderKey) <- keysFor sender
                    (recipientKey, _) <- keysFor recipient
                    tx <- mkTransferTx networkId inputs senderKey recipientKey
                    send node $ input "NewTx" ["transaction" .= tx]
                    let expected = Api.utxoFromTx tx
                    confirmed <- waitMatch 10 node $ \msg -> do
                      guard $ msg ^? key "tag" == Just "SnapshotConfirmed"
                      guard $ msg ^? key "headId" == Just (toJSON firstHead)
                      guard $ msg ^? key "snapshot" . key "number" == Just (toJSON number)
                      msg ^? key "snapshot" . key "utxo"
                    confirmed `shouldBe` toJSON expected
                    pure expected

              -- The deposit is snapshot 1. Each payment spends the previous snapshot's output.
              conwayFunds <- pay 2 Alice Bob firstFunds >>= pay 3 Bob Alice
              forkToDijkstra client stake
              payout <- pay 4 Alice Bob conwayFunds >>= pay 5 Bob Carol
              closeAndFanout client node firstHead 5 payout

              secondHead <- openHead node
              secondHead `shouldNotBe` firstHead
              depositFunds node secondHead sk secondFunds
              (bob, _) <- keysFor Bob
              withdrawal <- mkTransferTx networkId secondFunds sk bob
              send node $ input "Decommit" ["decommitTx" .= withdrawal]
              distributed <- waitMatch 15 node $ \msg -> do
                guard $ msg ^? key "tag" == Just "DecommitFinalized"
                guard $ msg ^? key "headId" == Just (toJSON secondHead)
                msg ^? key "distributedUTxO" . _JSON
              checkPayout client (Api.utxoFromTx withdrawal) distributed
              waitForSnapshotUTxO 10 node mempty
              closeAndFanout client node secondHead 2 mempty

    it "resumes a funded Conway Head after restarting hydra-node on Dijkstra" $ \tracer ->
      failAfter 90 $
        withClusterTempDir $ \tmpDir -> do
          (args, stake) <- setupGovernanceDevnet tmpDir
          withCardanoNode tracer tmpDir args $ \blockTime opts@DirectOptions{networkId, nodeSocket} -> do
            scriptIds <- publishHydraScriptsAs (Direct opts) Faucet
            (vk, sk) <- keysFor Alice
            funds <- seedFromFaucet (Direct opts) vk (Api.lovelaceToValue 50_000_000) nullTracer
            cfg <- chainConfigFor Faucet tmpDir (Direct opts) scriptIds [] (mkTestTiming blockTime)
            ports <- allocateHydraNodePortsFor [1]
            options <- prepareHydraNode cfg tmpDir 1 Fixture.aliceSk [] ports id
            let client = Client.localNodeConnectInfo networkId nodeSocket
                withNode :: (HydraClient -> IO a) -> IO a
                withNode action = withPreparedHydraNode nullTracer tmpDir 1 options $ \node -> do
                  waitForNodesSynced 10 [node]
                  action node

            (bob, _) <- keysFor Bob
            payment <- mkTransferTx networkId funds sk bob
            let expected = Api.utxoFromTx payment
            (headId, snapshot) <- withNode $ \node -> do
              headId <- openHead node
              depositFunds node headId sk funds
              send node $ input "NewTx" ["transaction" .= payment]
              waitForSnapshotUTxO 10 node expected
              snapshot <- getSnapshotConfirmed node
              pure (headId, snapshot)

            forkToDijkstra client stake

            withNode $ \node -> do
              getSnapshotConfirmed node `shouldReturn` snapshot
              closeAndFanout client node headId 2 expected

openHead :: HydraClient -> IO HeadId
openHead node = do
  send node $ input "Init" []
  waitMatch 10 node $ headIsOpenWith (Set.singleton Fixture.alice)

depositFunds :: HydraClient -> HeadId -> Secret (Api.SigningKey Api.PaymentKey) -> Api.UTxO -> IO ()
depositFunds node headId sk funds = do
  draft <- requestCommitTx node funds
  let deposit = withSecret sk (`Api.signTx` draft)
  void $ submitViaApi node deposit
  waitFor nullTracer 20 [node] $
    output "CommitFinalized" ["headId" .= headId, "depositTxId" .= txId deposit]
  waitForSnapshotUTxO 10 node funds

closeAndFanout :: Api.LocalNodeConnectInfo -> HydraClient -> HeadId -> SnapshotNumber -> Api.UTxO -> IO ()
closeAndFanout client node headId number expected = do
  send node $ input "Close" []
  closedAt <- waitMatch 15 node $ \msg -> do
    guard $ msg ^? key "tag" == Just "HeadIsClosed"
    guard $ msg ^? key "headId" == Just (toJSON headId)
    msg ^? key "snapshotNumber"
  closedAt `shouldBe` toJSON number
  waitFor nullTracer 15 [node] $ output "ReadyToFanout" ["headId" .= headId]
  send node $ input "Fanout" []
  finalized <- waitMatch 15 node $ \msg -> do
    guard $ msg ^? key "tag" == Just "HeadIsFinalized"
    guard $ msg ^? key "headId" == Just (toJSON headId)
    msg ^? key "finalizedUTxO" . _JSON
  checkPayout client expected finalized

checkPayout :: Api.LocalNodeConnectInfo -> Api.UTxO -> Api.UTxO -> Expectation
checkPayout client expected distributed = do
  UTxO.txOutputs distributed `shouldBe` UTxO.txOutputs expected
  unless (UTxO.null distributed) $ do
    InAnyShelleyBasedEra ShelleyBasedEraDijkstra paid <-
      Client.queryL1UTxO client QueryTip (Api.QueryUTxOByTxIn $ UTxO.inputSet distributed)
    compatibleUTxO paid `shouldBe` distributed

setupDijkstraDevnet :: FilePath -> IO CardanoNodeArgs
setupDijkstraDevnet tmpDir = do
  devnet <- getEnv "HYDRA_DIJKSTRA_DEVNET"
  args <- setupCardanoDevnet tmpDir
  readFileBS (devnet </> "genesis-dijkstra.json")
    >>= writeFileBS (tmpDir </> nodeDijkstraGenesisFile args)
  pure args{nodeExecutable = devnet </> "cardano-node", nodePort = Just 0}

-- Let a hard-fork proposal pass without votes on this single-pool devnet.
setupGovernanceDevnet :: FilePath -> IO (CardanoNodeArgs, Cardano.StakeCredential)
setupGovernanceDevnet tmpDir = do
  args <- setupDijkstraDevnet tmpDir
  let shelleyFile = tmpDir </> nodeShelleyGenesisFile args
      conwayFile = tmpDir </> nodeConwayGenesisFile args
  shelley <- readJsonFileThrow pure shelleyFile
  conway <- readJsonFileThrow pure conwayFile
  -- The stability window must fit inside an epoch for the fork to be announced.
  Aeson.encodeFile shelleyFile $
    shelley
      & key "securityParam" .~ Aeson.Number 12
      & key "epochLength" .~ Aeson.Number 120
  Aeson.encodeFile conwayFile $
    conway
      & key "poolVotingThresholds" . key "hardForkInitiation" .~ Aeson.Number 0
      & key "dRepVotingThresholds" . key "hardForkInitiation" .~ Aeson.Number 0
      & key "committeeMinSize" .~ Aeson.Number 0
      & key "committee" . key "threshold" . key "numerator" .~ Aeson.Number 0
  -- The proposal deposit must return to a registered stake credential.
  Just (Aeson.Object stakes) <- pure $ shelley ^? key "staking" . key "stake"
  [registered] <- pure $ KeyMap.keys stakes
  stake <- either (failure . show) pure $ Api.deserialiseFromRawBytesHex (encodeUtf8 $ Key.toText registered)
  pure (args, Cardano.StakeCredentialByKey stake)

forkToDijkstra :: Api.LocalNodeConnectInfo -> Cardano.StakeCredential -> IO ()
forkToDijkstra client stake = do
  params <- Client.queryProtocolParameters client QueryTip
  conway <- L.mkVersion (11 :: Int)
  dijkstra <- L.mkVersion (12 :: Int)
  L.pvMajor (params ^. L.ppProtocolVersionL) `shouldBe` conway
  (vk, sk) <- keysFor Faucet
  funds <- Client.queryUTxOFor client QueryTip vk
  start <- Client.querySystemStart client QueryTip
  history <- Client.queryEraHistory client QueryTip
  let action = Gov.InitiateHardfork L.SNothing (L.ProtVer dijkstra 0)
      Gov.Proposal proposal = Gov.createProposalProcedure ShelleyBasedEraConway L.Testnet (params ^. ppGovActionDepositL) stake action def
      body =
        Exp.defaultTxBodyContent
          & Builder.addKeyInputs (toList $ UTxO.inputSet funds)
          & Exp.setTxProposalProcedures (Exp.mkTxProposalProcedures @Api.ConwayEra [(proposal, Exp.AnyKeyWitnessPlaceholder)])
      change = Api.mkVkAddress (Api.localNodeNetworkId client) vk
  tx <- either (failure . show) pure $ buildTransactionWithBody params start history mempty change body funds
  Client.submitTransaction client $ withSecret sk (`Api.signTx` tx)
  waitForDijkstra client
  InAnyShelleyBasedEra ShelleyBasedEraDijkstra (Api.LedgerProtocolParameters updated) <- Client.queryL1ProtocolParameters client QueryTip
  L.pvMajor (updated ^. L.ppProtocolVersionL) `shouldBe` dijkstra

setupForkDevnet :: FilePath -> IO CardanoNodeArgs
setupForkDevnet tmpDir = do
  args <- setupDijkstraDevnet tmpDir
  let configFile = tmpDir </> nodeConfigFile args
  config <- readJsonFileThrow (Aeson.withObject "node config" pure) configFile
  -- Allow 25 seconds to publish scripts and capture the Conway point for historical queries.
  Aeson.encodeFile configFile $ KeyMap.insert "TestDijkstraHardForkAtEpoch" (Aeson.Number 50) config
  pure args

parseMaxRefScriptSizePerTx :: Aeson.Value -> Parser Word32
parseMaxRefScriptSizePerTx = Aeson.withObject "Dijkstra protocol parameters" (.: "maxRefScriptSizePerTx")

checkDijkstraLifecycle :: Word32 -> DirectOptions -> CardanoChainConfig -> HydraClient -> ChainObserverHandle -> Expectation
checkDijkstraLifecycle expectedLimit opts@DirectOptions{networkId, nodeSocket} cfg node observer = do
  let client = Client.localNodeConnectInfo networkId nodeSocket
  (vk, sk) <- keysFor Faucet
  let address = buildAddress vk networkId
  let byAddress = Api.QueryUTxOByAddress $ Set.singleton $ Api.AddressShelley address
  registry <- runBackend (Direct opts) $ queryScriptRegistry $ hydraScriptsTxId cfg
  point <- Client.queryTip client
  let conwayPoint = QueryAt point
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

  InAnyShelleyBasedEra ShelleyBasedEraConway _ <- Client.queryL1ProtocolParameters client conwayPoint
  previous <- Client.queryUTxO client conwayPoint [address]
  UTxO.inputSet previous `shouldBe` inputs
  compatibleUTxO outputs `shouldBe` previous

  -- Use the faucet's only output as both seed and collateral.
  [seed] <- pure $ toList inputs
  systemStart <- Client.querySystemStart client QueryTip
  history <- Client.queryEraHistory client QueryTip
  let changeAddress = Api.shelleyAddressInEra ShelleyBasedEraDijkstra address
      headParams = Fixture.testHeadParameters{parties = [Fixture.alice]}
      body =
        initTxBody networkId params seed [verificationKeyToOnChainId vk] headParams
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
  opened <- submitAndWait client signed
  -- The faucet seed is now spent. A historical wallet query must still see it.
  (walletPoint, InAnyShelleyBasedEra ShelleyBasedEraConway historical) <- Client.queryL1WalletUTxO client conwayPoint address
  (walletPoint, historical) `shouldBe` (point, previous)
  Observe.Init Observe.InitObservation{Observe.headId = openedId, Observe.headParameters = observedParams} <-
    pure $ Observe.observeHeadTx networkId outputs signed
  openedId `shouldBe` mkHeadId (HeadTokens.headPolicyId seed)
  observedParams `shouldBe` headParams
  let headIdText = Api.serialiseToRawBytesHexText openedId
      nodeSees tag = waitMatch 5 node $ \msg -> do
        guard $ msg ^? key "tag" == Just tag
        guard $ msg ^? key "headId" == Just (toJSON openedId)
  nodeSees "HeadIsOpen"
  chainObserverSees observer "HeadInitTx" headIdText
  let openInput = Api.mkTxIn signed 0
  Just openOutput <- pure $ UTxO.resolveTxIn openInput opened
  opened `UTxO.difference` UTxO.singleton openInput openOutput `shouldBe` changeUTxO

  -- Resolve the pre-fork scripts in the current era for wallet evaluation.
  let refs = UTxO.inputSet $ registryUTxO registry
  InAnyShelleyBasedEra ShelleyBasedEraDijkstra scripts <- Client.queryL1UTxO client QueryTip (Api.QueryUTxOByTxIn refs)
  compatibleUTxO scripts `shouldBe` registryUTxO registry
  let balance headUTxO fuel partial = do
        tx <-
          either (failure . show) pure $
            Wallet.coverFeeWith params systemStart epochInfo (scripts <> headUTxO) (Wallet.toLedgerMap fuel) partial
        pure $ withSecret sk (`Api.signTx` tx)
      policy = HeadTokens.headPolicyId seed
      period = contestationPeriod headParams
      openThread =
        OpenThreadOutput
          { openThreadUTxO = (openInput, openOutput)
          , openContestationPeriod = ContestationPeriod.toChain period
          , openDepositPeriod = DepositPeriod.toChain (depositPeriod headParams)
          , openParties = partyToChain <$> parties headParams
          }
  Api.ChainPoint start _ <- Client.queryTip client
  let end = start + 20
  endTime <- either (failure . toString) pure $ slotToUTCTimeWith systemStart history end
  let close = closeTx registry vk policy 0 (InitialSnapshot $ mkHeadId policy) start (end, endTime) openThread NoThing
  signedClose <- balance (UTxO.singleton openInput openOutput) changeUTxO close
  -- The devnet charges 15 lovelace per byte, twice that for the last byte.
  let Api.Coin withRefs = estimateMinFeeWith params scripts signedClose mempty
      Api.Coin withoutRefs = estimateMinFeeWith params mempty signedClose mempty
  (withRefs - withoutRefs) `shouldBe` 15 * (fromIntegral (headScriptSize hydraScriptCatalogue) + 1)
  closed <- submitAndWait client signedClose
  Observe.Close Observe.CloseObservation{Observe.headId = closedId, Observe.snapshotNumber = 0} <-
    pure $ Observe.observeHeadTx networkId opened signedClose
  closedId `shouldBe` openedId
  nodeSees "HeadIsClosed"
  chainObserverSees observer "HeadCloseTx" headIdText

  let closedInput = Api.mkTxIn signedClose 0
  Just closedOutput <- pure $ UTxO.resolveTxIn closedInput closed
  let closedHead = UTxO.singleton closedInput closedOutput
      deadline = addUTCTime (ContestationPeriod.toNominalDiffTime period) endTime
  deadlineSlot <- either (failure . toString) pure $ slotFromUTCTimeWith systemStart history deadline
  fanout <-
    either (failure . toString) pure $
      fanoutTx registry mempty Nothing Nothing (closedInput, closedOutput) deadlineSlot (HeadTokens.mkHeadTokenScript seed)
  signedFanout <- balance closedHead (UTxO.difference closed closedHead) fanout
  let waitForDeadline = do
        Api.ChainPoint tip _ <- Client.queryTip client
        when (tip <= deadlineSlot) $ threadDelay 0.1 >> waitForDeadline
  waitForDeadline
  -- Start on Dijkstra with the pre-fork registry. Replay from Conway before
  -- submitting the last transaction so the wallet must also follow live blocks.
  ctx <- runDirectBackend opts $ loadChainContext cfg Fixture.alice
  wallet <- mkTinyWallet (runDirectBackend opts) nullTracer cfg
  let checkFuel fuel = do
        [(fuelInput, fuelOutput)] <- pure $ UTxO.toList fuel
        Just expected <- pure $ toHeadOutput fuelOutput
        atomically (Wallet.getUTxO wallet) `shouldReturn` Wallet.toLedgerMap (UTxO.singleton fuelInput expected)
  checkFuel (closed `UTxO.difference` closedHead)
  events <- newLabelledTQueueIO "fork-observations"
  let callback = \case
        Observation{observedTx, newChainState} -> atomically $ writeTQueue events (observedTx, spendableUTxO newChainState)
        Tick{} -> pure ()
        Rollback{} -> pure ()
        PostTxError{} -> failure "Unexpected submission error"
      next = atomically $ readTQueue events
  withDirectChain opts nullTracer cfg{startChainFrom = Just point} ctx wallet (initHistory initialChainState) callback $ \_ -> do
    (OnInitTx{headId = initId}, afterInit) <- next
    initId `shouldBe` openedId
    UTxO.inputSet afterInit `shouldBe` UTxO.inputSet opened
    (OnCloseTx{headId = closeId}, afterClose) <- next
    closeId `shouldBe` openedId
    UTxO.inputSet afterClose `shouldBe` UTxO.inputSet closed
    paid <- submitAndWait client signedFanout
    nodeSees "HeadIsFinalized"
    chainObserverSees observer "HeadFanoutTx" headIdText
    UTxO.size paid `shouldBe` 1
    Observe.observeHeadTx networkId closed signedFanout
      `shouldBe` Observe.Fanout (Observe.FanoutObservation openedId mempty)
    (observed, afterFanout) <- next
    observed `shouldBe` OnFanoutTx openedId mempty
    UTxO.inputSet afterFanout `shouldBe` UTxO.inputSet paid
    checkFuel paid
    Wallet.reset wallet
    checkFuel paid

-- | Wait for all outputs of a valid transaction to appear on the devnet.
submitAndWait :: Api.LocalNodeConnectInfo -> Cardano.Tx Api.DijkstraEra -> IO (UTxO.UTxO Api.DijkstraEra)
submitAndWait client tx = do
  Client.submitTransaction client tx
  let expected = UTxO.fromList $ zip (Api.mkTxIn tx <$> [0 ..]) (Api.toCtxUTxOTxOut <$> Api.txOuts' tx)
      query = Api.QueryUTxOByTxIn $ UTxO.inputSet expected
      waitForOutputs = do
        InAnyShelleyBasedEra ShelleyBasedEraDijkstra confirmed <- Client.queryL1UTxO client QueryTip query
        if UTxO.null confirmed then threadDelay 0.1 >> waitForOutputs else pure confirmed
  confirmed <- waitForOutputs
  confirmed `shouldBe` expected
  pure confirmed

waitForDijkstra :: Api.LocalNodeConnectInfo -> IO ()
waitForDijkstra client = do
  era <- Client.runQuery client QueryTip Api.QueryCurrentEra
  unless (era == Api.AnyCardanoEra Api.DijkstraEra) $ do
    threadDelay 0.1
    waitForDijkstra client
