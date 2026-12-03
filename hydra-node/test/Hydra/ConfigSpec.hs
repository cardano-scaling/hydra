{-# LANGUAGE OverloadedRecordDot #-}

module Hydra.ConfigSpec where

import Hydra.Node.ActivationDelay qualified as ActivationDelay
import Hydra.Prelude
import Test.Hydra.Prelude

import Control.Tracer.JSON (Verbosity (..))
import Hydra.Cardano.Api (NetworkId (..), NetworkMagic (..))
import Hydra.Config (isSelfAddress, loadConfig, resolvePaths)
import Hydra.Network (Host (..))
import Hydra.Node.RunConfig (TLSCredentials (..), parseRunConfig, peerKeyFiles, tlsCredentials)
import Hydra.Options (
  CardanoChainConfig (..),
  ChainBackendOptions (..),
  ChainConfig (..),
  DirectOptions (..),
  LedgerConfig (..),
  OfflineChainConfig (..),
  ParserResult (..),
  RunOptions (..),
  applyRunOptionsOverrides,
  defaultCardanoChainConfig,
  defaultRunOptions,
  parseRunOptionsOverrides,
 )
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, hPutStr)
import System.IO.Temp (withSystemTempFile)

spec :: Spec
spec = do
  describe "loadConfig" $ do
    it "loads a minimal YAML file and uses defaults" $ do
      withYaml "{}\n" $ \path dir -> do
        opts <- loadConfig path
        opts `shouldBe` resolvePaths dir defaultRunOptions

    it "parses node-id" $ do
      withYaml "node-id: my-node\n" $ \path _dir -> do
        opts <- loadConfig path
        nodeId opts `shouldBe` "my-node"

    it "parses listen as HOST:PORT string" $ do
      withYaml "listen: \"127.0.0.1:9001\"\n" $ \path _dir -> do
        opts <- loadConfig path
        listen opts `shouldBe` Host "127.0.0.1" 9001

    it "parses peers list (plain string format)" $ do
      withYaml "peers:\n  - \"peer1:5001\"\n  - \"peer2:5002\"\n" $ \path _dir -> do
        opts <- loadConfig path
        peers opts `shouldBe` [Host "peer1" 5001, Host "peer2" 5002]

    it "parses peers with hydra and cardano verification keys" $ do
      let yaml =
            "peers:\n\
            \  - address: \"peer1:5001\"\n\
            \    hydra-verification-key: peer1.hydra.vk\n\
            \    cardano-verification-key: peer1.cardano.vk\n\
            \  - address: \"peer2:5002\"\n\
            \    hydra-verification-key: peer2.hydra.vk\n\
            \    cardano-verification-key: peer2.cardano.vk\n"
      withYaml yaml $ \path dir -> do
        opts <- loadConfig path
        peers opts `shouldBe` [Host "peer1" 5001, Host "peer2" 5002]
        hydraVerificationKeys opts `shouldBe` [dir </> "peer1.hydra.vk", dir </> "peer2.hydra.vk"]
        case chainConfig opts of
          Cardano cfg ->
            cardanoVerificationKeys cfg
              `shouldBe` [dir </> "peer1.cardano.vk", dir </> "peer2.cardano.vk"]
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

    it "parses mirror peers with null keys" $ do
      let yaml =
            "peers:\n\
            \  - address: \"peer1:5001\"\n\
            \    hydra-verification-key: peer1.hydra.vk\n\
            \    cardano-verification-key: peer1.cardano.vk\n\
            \  - address: \"mirror:5002\"\n"
      withYaml yaml $ \path dir -> do
        opts <- loadConfig path
        peers opts `shouldBe` [Host "peer1" 5001, Host "mirror" 5002]
        hydraVerificationKeys opts `shouldBe` [dir </> "peer1.hydra.vk"]
        case chainConfig opts of
          Cardano cfg ->
            cardanoVerificationKeys cfg `shouldBe` [dir </> "peer1.cardano.vk"]
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

    it "parses peers with mixed formats" $ do
      let yaml =
            "peers:\n\
            \  - \"peer1:5001\"\n\
            \  - address: \"peer2:5002\"\n\
            \    hydra-verification-key: peer2.hydra.vk\n\
            \    cardano-verification-key: peer2.cardano.vk\n"
      withYaml yaml $ \path dir -> do
        opts <- loadConfig path
        peers opts `shouldBe` [Host "peer1" 5001, Host "peer2" 5002]
        hydraVerificationKeys opts `shouldBe` [dir </> "peer2.hydra.vk"]
        case chainConfig opts of
          Cardano cfg ->
            cardanoVerificationKeys cfg `shouldBe` [dir </> "peer2.cardano.vk"]
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

    it "filters self from peers when address matches advertise" $ do
      let yaml =
            "listen: \"0.0.0.0:5001\"\n\
            \advertise: \"127.0.0.1:5001\"\n\
            \peers:\n\
            \  - address: \"127.0.0.1:5001\"\n\
            \    hydra-verification-key: self.hydra.vk\n\
            \    cardano-verification-key: self.cardano.vk\n\
            \  - address: \"peer2:5002\"\n\
            \    hydra-verification-key: peer2.hydra.vk\n\
            \    cardano-verification-key: peer2.cardano.vk\n"
      withYaml yaml $ \path dir -> do
        opts <- loadConfig path
        peers opts `shouldBe` [Host "peer2" 5002]
        hydraVerificationKeys opts `shouldBe` [dir </> "peer2.hydra.vk"]
        case chainConfig opts of
          Cardano cfg ->
            cardanoVerificationKeys cfg `shouldBe` [dir </> "peer2.cardano.vk"]
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

    it "filters self from peers when address matches listen (no advertise)" $ do
      let yaml =
            "listen: \"0.0.0.0:5001\"\n\
            \peers:\n\
            \  - address: \"0.0.0.0:5001\"\n\
            \  - \"peer2:5002\"\n"
      withYaml yaml $ \path _dir -> do
        opts <- loadConfig path
        peers opts `shouldBe` [Host "peer2" 5002]

    it "filters self when listen is wildcard 0.0.0.0 and peer uses 127.0.0.1" $ do
      -- Regression: string equality on "0.0.0.0" vs "127.0.0.1" would not
      -- match. The normalized self-filter treats wildcard listen addresses
      -- as matching any peer on the same port.
      let yaml =
            "listen: \"0.0.0.0:5001\"\n\
            \peers:\n\
            \  - address: \"127.0.0.1:5001\"\n\
            \    hydra-verification-key: self.hydra.vk\n\
            \    cardano-verification-key: self.cardano.vk\n\
            \  - address: \"peer2:5002\"\n\
            \    hydra-verification-key: peer2.hydra.vk\n\
            \    cardano-verification-key: peer2.cardano.vk\n"
      withYaml yaml $ \path dir -> do
        opts <- loadConfig path
        peers opts `shouldBe` [Host "peer2" 5002]
        hydraVerificationKeys opts `shouldBe` [dir </> "peer2.hydra.vk"]
        case chainConfig opts of
          Cardano cfg ->
            cardanoVerificationKeys cfg `shouldBe` [dir </> "peer2.cardano.vk"]
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

    it "filters self when listen uses 127.0.0.1 and peer uses localhost" $ do
      -- Both sides are loopback; normalized filter treats them as equivalent.
      let yaml =
            "listen: \"127.0.0.1:5001\"\n\
            \peers:\n\
            \  - address: \"localhost:5001\"\n\
            \  - \"peer2:5002\"\n"
      withYaml yaml $ \path _dir -> do
        opts <- loadConfig path
        peers opts `shouldBe` [Host "peer2" 5002]

    it "rejects peer entry with only hydra-verification-key" $ do
      let yaml =
            "peers:\n\
            \  - address: \"peer1:5001\"\n\
            \    hydra-verification-key: peer1.hydra.vk\n"
      withYaml yaml $ \path _dir -> do
        loadConfig path `shouldThrow` anyException

    it "rejects peer entry with only cardano-verification-key" $ do
      let yaml =
            "peers:\n\
            \  - address: \"peer1:5001\"\n\
            \    cardano-verification-key: peer1.cardano.vk\n"
      withYaml yaml $ \path _dir -> do
        loadConfig path `shouldThrow` anyException

    it "rejects chain config that sets both network and hydra-scripts-tx-id" $ do
      let yaml =
            "chain:\n\
            \  mode: cardano\n\
            \  network: preview\n\
            \  hydra-scripts-tx-id:\n\
            \    - \"0000000000000000000000000000000000000000000000000000000000000000\"\n"
      withYaml yaml $ \path _dir -> do
        loadConfig path `shouldThrow` anyException

    it "reports a readable YAML decode error (wraps underlying parser output)" $ do
      -- ':' without a key produces a YAML-level parse error; the custom
      -- wrapper should include the file path and the YAML library's
      -- pretty-printed message.
      withYaml ":broken\n" $ \path _dir -> do
        loadConfig path `shouldThrow` anyException

    it "parses api-host and api-port" $ do
      withYaml "api-host: \"0.0.0.0\"\napi-port: 9000\n" $ \path _dir -> do
        opts <- loadConfig path
        (show (apiHost opts) :: String) `shouldBe` "0.0.0.0"
        apiPort opts `shouldBe` 9000

    it "parses quiet flag" $ do
      withYaml "quiet: true\n" $ \path _dir -> do
        opts <- loadConfig path
        verbosity opts `shouldBe` Quiet

    it "parses hydra-signing-key" $ do
      withYaml "hydra-signing-key: my.sk\n" $ \path dir -> do
        opts <- loadConfig path
        hydraSigningKey opts `shouldBe` dir </> "my.sk"

    it "parses persistence-dir (absolute path unchanged)" $ do
      withYaml "persistence-dir: /some/path\n" $ \path _dir -> do
        opts <- loadConfig path
        persistenceDir opts `shouldBe` "/some/path"

    it "parses ledger-protocol-parameters" $ do
      withYaml "ledger-protocol-parameters: my-params.json\n" $ \path dir -> do
        opts <- loadConfig path
        ledgerConfig opts `shouldBe` CardanoLedgerConfig (dir </> "my-params.json")

    it "parses chain with direct backend options" $ do
      let yaml =
            "chain:\n\
            \  mode: cardano\n\
            \  cardano-signing-key: cardano.sk\n\
            \  backend:\n\
            \    mode: direct\n\
            \    testnet-magic: 2\n\
            \    node-socket: node.socket\n"
      withYaml yaml $ \path dir -> do
        opts <- loadConfig path
        case chainConfig opts of
          Cardano cfg -> do
            cardanoSigningKey cfg `shouldBe` dir </> "cardano.sk"
            case chainBackendOptions cfg of
              Direct DirectOptions{networkId, nodeSocket} -> do
                networkId `shouldBe` Testnet (NetworkMagic 2)
                nodeSocket `shouldBe` fromString (dir </> "node.socket")
              other -> expectationFailure $ "Expected Direct, got: " <> show other
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

    it "parses offline chain config" $ do
      let seed = replicate 64 '0'
          yaml = "chain:\n  mode: offline\n  offline-head-seed: \"" <> seed <> "\"\n"
      withYaml yaml $ \path dir -> do
        opts <- loadConfig path
        case chainConfig opts of
          Offline OfflineChainConfig{initialUTxOFile, ledgerGenesisFile} -> do
            initialUTxOFile `shouldBe` dir </> "utxo.json"
            ledgerGenesisFile `shouldBe` Nothing
          other -> expectationFailure $ "Expected Offline chain, got: " <> show other

    it "fails with helpful error on invalid chain mode" $ do
      withYaml "chain:\n  mode: unknown\n" $ \path _dir -> do
        loadConfig path `shouldThrow` anyException

    it "fails with helpful error on invalid HOST:PORT format" $ do
      withYaml "listen: \"not-a-host\"\n" $ \path _dir -> do
        loadConfig path `shouldThrow` anyException

    it "fails with helpful error on unknown top-level key" $ do
      withYaml "api-prot: 4001\n" $ \path _dir -> do
        loadConfig path `shouldThrow` anyException

    it "fails with helpful error on unknown chain key" $ do
      withYaml "chain:\n  mode: cardano\n  unknown-key: foo\n" $ \path _dir -> do
        loadConfig path `shouldThrow` anyException

    -- The node relying on its own period being positive is what lets it ignore
    -- an Init carrying a non-positive one, instead of needing the minting policy
    -- to rule that out. The command line always rejected these; a config file
    -- used to accept `0`. Companion to GHSA-jx3f-q6r3-833f.
    it "fails on a non-positive contestation period" $ do
      forM_ ["0", "-1"] $ \value ->
        withYaml ("chain:\n  mode: cardano\n  contestation-period: " <> value <> "\n") $ \path _dir ->
          loadConfig path `shouldThrow` anyException

    -- Zero is allowed for these, unlike the contestation period: it is what a
    -- sub-second period truncates to. A negative one would invert the window.
    it "fails on a negative deposit period or activation" $ do
      forM_ ["deposit-period", "deposit-activation"] $ \key ->
        withYaml ("chain:\n  mode: cardano\n  " <> key <> ": -1\n") $ \path _dir ->
          loadConfig path `shouldThrow` anyException

    it "fails on a sub-millisecond deposit period but not activation" $ do
      withYaml "chain:\n  mode: cardano\n  deposit-period: 0.0005\n" $ \path _dir ->
        loadConfig path `shouldThrow` anyException
      withYaml "chain:\n  mode: cardano\n  deposit-activation: 0.0005\n" $ \path _dir -> do
        opts <- loadConfig path
        case chainConfig opts of
          Cardano cfg -> ActivationDelay.toNominalDiffTime cfg.depositActivation `shouldBe` 0.0005
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

    it "defaults to cardano chain config when chain section is absent" $ do
      withYaml "{}\n" $ \path dir -> do
        opts <- loadConfig path
        case chainConfig opts of
          Cardano cfg -> do
            -- Non-path fields match defaults
            cfg.hydraScriptsTxId `shouldBe` defaultCardanoChainConfig.hydraScriptsTxId
            cfg.cardanoVerificationKeys `shouldBe` []
            cfg.startChainFrom `shouldBe` Nothing
            cfg.contestationPeriod `shouldBe` defaultCardanoChainConfig.contestationPeriod
            cfg.depositPeriod `shouldBe` defaultCardanoChainConfig.depositPeriod
            cfg.depositActivation `shouldBe` defaultCardanoChainConfig.depositActivation
            -- Path fields are resolved relative to the config directory
            cfg.cardanoSigningKey `shouldBe` dir </> defaultCardanoChainConfig.cardanoSigningKey
            case cfg.chainBackendOptions of
              Direct d -> d.nodeSocket `shouldBe` fromString (dir </> "node.socket")
              other -> expectationFailure $ "Expected Direct backend, got: " <> show other
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

  describe "isSelfAddress" $ do
    let h = Host
    it "matches exact host:port when no advertise is set" $
      isSelfAddress (h "192.168.1.10" 5001) Nothing (h "192.168.1.10" 5001) `shouldBe` True
    it "does not match different ports" $
      isSelfAddress (h "192.168.1.10" 5001) Nothing (h "192.168.1.10" 5002) `shouldBe` False
    it "treats wildcard 0.0.0.0 as matching loopback peers on the same port" $
      isSelfAddress (h "0.0.0.0" 5001) Nothing (h "127.0.0.1" 5001) `shouldBe` True
    it "does NOT treat wildcard listen as matching an arbitrary remote host on the same port" $
      -- A peer at 172.16.0.5:5001 is a legitimate other-host participant, not self.
      isSelfAddress (h "0.0.0.0" 5001) Nothing (h "172.16.0.5" 5001) `shouldBe` False
    it "treats wildcard listen with identical wildcard peer as self (self-entry convention)" $
      isSelfAddress (h "0.0.0.0" 5001) Nothing (h "0.0.0.0" 5001) `shouldBe` True
    it "treats loopback forms as equivalent" $ do
      isSelfAddress (h "127.0.0.1" 5001) Nothing (h "localhost" 5001) `shouldBe` True
      isSelfAddress (h "localhost" 5001) Nothing (h "127.0.0.1" 5001) `shouldBe` True
      isSelfAddress (h "127.0.0.1" 5001) Nothing (h "::1" 5001) `shouldBe` True
    it "does not match a non-loopback host when listen is loopback" $
      isSelfAddress (h "127.0.0.1" 5001) Nothing (h "example.com" 5001) `shouldBe` False
    it "requires exact match against advertise when set" $ do
      isSelfAddress (h "0.0.0.0" 5001) (Just (h "node.example.com" 5001)) (h "node.example.com" 5001)
        `shouldBe` True
      -- A peer on a loopback address is NOT self when advertise is explicit.
      isSelfAddress (h "0.0.0.0" 5001) (Just (h "node.example.com" 5001)) (h "127.0.0.1" 5001)
        `shouldBe` False

  describe "configuration overrides" $ do
    it "combines TLS credentials across YAML and CLI after resolving paths" $
      withYaml "tls-cert: server.pem\n" $ \path dir -> do
        base <- loadConfig path
        merged <- overrideOptions base ["--tls-key", "cli-key.pem"]
        config <- either (fail . show) pure $ parseRunConfig merged
        tlsCredentials config `shouldBe` Just (TLSCredentials (dir </> "server.pem") "cli-key.pem")

    it "retains signing peer pairs when CLI keys append to YAML keys" $
      withYaml "peers:\n  - address: peer1:5001\n    hydra-verification-key: h1.vk\n    cardano-verification-key: c1.vk\n" $ \path dir -> do
        base <- loadConfig path
        merged <- overrideOptions base ["--hydra-verification-key", "h2.vk", "--cardano-verification-key", "c2.vk"]
        config <- either (fail . show) pure $ parseRunConfig merged
        peerKeyFiles config `shouldBe` [(dir </> "h1.vk", dir </> "c1.vk"), ("h2.vk", "c2.vk")]

    it "rejects mixed chain and backend flags"
      $ forM_
        [ ["--offline-head-seed", "0001", "--contestation-period", "200s"]
        , ["--blockfrost", "project.txt", "--node-socket", "node.socket"]
        ]
      $ \args -> case parseRunOptionsOverrides args of
        Success patch -> applyRunOptionsOverrides defaultRunOptions patch `shouldSatisfy` isLeft
        Failure{} -> pure ()
        CompletionInvoked{} -> expectationFailure "Unexpected shell completion while parsing chain flags"

    it "CLI flag overrides YAML value" $ do
      withYaml "node-id: from-yaml\n" $ \path _dir -> do
        base <- loadConfig path
        merged <- overrideOptions base ["--node-id", "from-cli"]
        nodeId merged `shouldBe` "from-cli"

    it "YAML value wins when CLI leaves field at default" $ do
      withYaml "node-id: from-yaml\n" $ \path _dir -> do
        base <- loadConfig path
        merged <- overrideOptions base []
        nodeId merged `shouldBe` "from-yaml"

    it "CLI hydra-scripts-tx-id merges into YAML chain config" $ do
      let yaml =
            "chain:\n\
            \  mode: cardano\n\
            \  cardano-signing-key: yaml.sk\n"
      withYaml yaml $ \path dir -> do
        base <- loadConfig path
        let txId = replicate 64 '0'
        merged <- overrideOptions base ["--hydra-scripts-tx-id", txId]
        case chainConfig merged of
          Cardano cfg -> do
            cardanoSigningKey cfg `shouldBe` dir </> "yaml.sk"
            hydraScriptsTxId cfg `shouldNotBe` []
          other -> expectationFailure $ "Expected Cardano, got: " <> show other

  describe "explicit configuration values" $ do
    it "lets an explicit CLI default override YAML" $
      withYaml "api-port: 4999\n" $ \path _ -> do
        base <- loadConfig path
        merged <- overrideOptions base ["--api-port", "4001"]
        merged.apiPort `shouldBe` 4001

    it "retains an explicitly configured derived unsynced period" $
      withYaml "chain:\n  contestation-period: 100\n  unsynced-period: 50\n" $ \path _ -> do
        base <- loadConfig path
        merged <- overrideOptions base ["--contestation-period", "200s"]
        case merged.chainConfig of
          Cardano cfg -> cfg.unsyncedPeriod `shouldBe` Just 50
          Offline{} -> failure "expected Cardano config"

    it "keeps an absent unsynced period available for derivation after merging" $
      withYaml "chain:\n  contestation-period: 100\n" $ \path _ -> do
        base <- loadConfig path
        merged <- overrideOptions base ["--contestation-period", "200s"]
        case merged.chainConfig of
          Cardano cfg -> cfg.unsyncedPeriod `shouldBe` Nothing
          Offline{} -> failure "expected Cardano config"

    forM_ ["api-port: -1", "api-port: 65536", "monitoring-port: 65536", "persistence-rotate-after: 0"] $ \config ->
      it ("rejects " <> config) $
        withYaml (config <> "\n") $
          \path _ -> loadConfig path `shouldThrow` anyException

  describe "demo configs (demo/configs/*.yaml)" $ do
    -- Guard against the committed demo configs drifting away from the
    -- validation rules enforced by loadConfig + parseRunConfig.
    forM_ ["alice.yaml", "bob.yaml", "carol.yaml", "alice-mirror.yaml"] $ \name ->
      it ("loads and validates " <> name) $ do
        opts <- loadConfig ("../demo/configs/" <> name)
        parseRunConfig opts `shouldSatisfy` isRight
        -- Self entry (if any) is filtered out, leaving exactly 3 peers:
        -- the two other signers plus (depending on which config) either
        -- the mirror or the primary alice.
        length (peers opts) `shouldBe` 3
        -- 2 other signing peers → 2 hydra-verification-keys.
        length (hydraVerificationKeys opts) `shouldBe` 2
        case chainConfig opts of
          Cardano cfg ->
            length (cardanoVerificationKeys cfg) `shouldBe` 2
          other -> expectationFailure $ "Expected Cardano chain, got: " <> show other

-- | Write YAML content to a temporary file and run the action with its path
-- and the directory containing it (for constructing expected resolved paths).
withYaml :: String -> (FilePath -> FilePath -> IO a) -> IO a
withYaml content action =
  withSystemTempFile "hydra-config-.yaml" $ \path h -> do
    hPutStr h content
    hClose h
    action path (takeDirectory path)

overrideOptions :: RunOptions -> [String] -> IO RunOptions
overrideOptions base args = case parseRunOptionsOverrides args of
  Success patch -> either fail pure $ applyRunOptionsOverrides base patch
  Failure{} -> fail $ "Could not parse overrides: " <> show args
  CompletionInvoked{} -> fail "Unexpected shell completion while parsing overrides"
