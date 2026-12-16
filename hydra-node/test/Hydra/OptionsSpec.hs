{-# LANGUAGE OverloadedLabels #-}

module Hydra.OptionsSpec where

import Data.Maybe (fromJust)
import Hydra.Node.ActivationDelay qualified as ActivationDelay
import Hydra.Prelude
import Test.Hydra.Prelude hiding (HydraTestnet (..))

import Control.Lens ((.~))
import Data.Generics.Labels ()
import Hydra.Cardano.Api (
  ChainPoint (..),
  NetworkId (..),
  NetworkMagic (..),
  TxId,
  serialiseToRawBytesHexText,
 )
import Hydra.Chain (maximumNumberOfParties)
import Hydra.Network (Host (Host))
import Hydra.NetworkVersions (hydraNodeVersion, parseNetworkTxIds, publishedScriptsNetworks)
import Hydra.Node.RunConfig (parseRunConfig)
import Hydra.Options (
  BlockfrostOptions (..),
  CardanoChainConfig (..),
  ChainBackendOptions (..),
  ChainConfig (..),
  Command (..),
  DirectOptions (..),
  GenerateKeyPair (GenerateKeyPair),
  InvalidOptions (..),
  LedgerConfig (..),
  OfflineChainConfig (..),
  ParserResult (..),
  PublishOptions (..),
  RunOptions (..),
  defaultCardanoChainConfig,
  defaultDirectOptions,
  defaultLedgerConfig,
  defaultRunOptions,
  mkRotationConfig,
  outputFile,
  parseHydraCommandFromArgs,
  renderFailure,
  toArgs,
 )
import Hydra.Tx.ContestationPeriod (ContestationPeriod (UnsafeContestationPeriod))
import Test.Aeson.GenericSpecs (roundtripAndGoldenSpecs)
import Test.Hydra.Options ()
import Test.QuickCheck (Property, chooseEnum, counterexample, forAll, property, vectorOf, (===))
import Text.Regex.TDFA ((=~))

-- | Default options as parsed by the publish command parser.
defaultPublishOptions :: PublishOptions
defaultPublishOptions =
  PublishOptions
    { chainBackendOptions = Direct defaultDirectOptions
    , publishSigningKey = "cardano.sk"
    }

spec :: Spec
spec = parallel $
  describe "Hydra Node RunOptions" $ do
    let genKeyString = vectorOf 10 $ chooseEnum ('a', 'z')
        genCardanoAndHydraKeys f1 f2 = flip generateWith 42 $ do
          cks <- replicateM (f1 maximumNumberOfParties) genKeyString
          hks <- replicateM (f2 maximumNumberOfParties) genKeyString
          pure (cks, hks)
        networkTxIds network =
          case parseNetworkTxIds hydraNodeVersion network of
            Left err -> error err
            Right txIds -> txIds
        testTxId = fromString (replicate 64 '0') :: TxId
        runnableOptions = defaultRunOptions{chainConfig = Cardano defaultCardanoChainConfig{hydraScriptsTxId = [testTxId]}}

    it ("parseRunConfig: using more than " <> show maximumNumberOfParties <> " parties should error out") $ do
      let (cardanoKeys, hydraKeys) = genCardanoAndHydraKeys (+ 2) (+ 1)
          chainCfg = Cardano defaultCardanoChainConfig{hydraScriptsTxId = [testTxId], cardanoVerificationKeys = cardanoKeys}
      parseRunConfig (defaultRunOptions{hydraVerificationKeys = hydraKeys, chainConfig = chainCfg})
        `shouldBe` Left MaximumNumberOfPartiesExceeded
    it "parseRunConfig: loaded cardano keys needs to match with the hydra keys length" $ do
      let (cardanoKeys, hydraKeys) = genCardanoAndHydraKeys (subtract 2) (subtract 1)
          chainCfg = Cardano defaultCardanoChainConfig{hydraScriptsTxId = [testTxId], cardanoVerificationKeys = cardanoKeys}
      parseRunConfig (defaultRunOptions{hydraVerificationKeys = hydraKeys, chainConfig = chainCfg})
        `shouldBe` Left CardanoAndHydraKeysMismatch

    it "parseRunConfig: missing hydra scripts transaction ids should error out" $ do
      let chainCfg = Cardano defaultCardanoChainConfig{hydraScriptsTxId = []}
      parseRunConfig (defaultRunOptions{chainConfig = chainCfg})
        `shouldBe` Left MissingHydraScriptsTxId

    it "parseRunConfig: accepts custom hydra scripts transaction ids" $ do
      let chainCfg = Cardano defaultCardanoChainConfig{hydraScriptsTxId = [testTxId]}
      parseRunConfig (defaultRunOptions{chainConfig = chainCfg})
        `shouldSatisfy` isRight

    it "parseRunConfig: accepts published scripts on their matching network" $
      forM_ publishedScriptsNetworks $ \(network, networkId) -> do
        let chainCfg =
              Cardano
                defaultCardanoChainConfig
                  { hydraScriptsTxId = networkTxIds network
                  , chainBackendOptions = Direct defaultDirectOptions{networkId = networkId}
                  }
        parseRunConfig (defaultRunOptions{chainConfig = chainCfg})
          `shouldSatisfy` isRight

    it "parseRunConfig: rejects published scripts on a different network" $
      forM_ publishedScriptsNetworks $ \(network, matchingNetworkId) -> do
        let networkId = case matchingNetworkId of
              Mainnet -> Testnet (NetworkMagic 1)
              Testnet{} -> Mainnet
            chainCfg =
              Cardano
                defaultCardanoChainConfig
                  { hydraScriptsTxId = networkTxIds network
                  , chainBackendOptions = Direct defaultDirectOptions{networkId = networkId}
                  }
        parseRunConfig (defaultRunOptions{chainConfig = chainCfg})
          `shouldBe` Left NetworkMismatch

    it "parseRunConfig: rejects reversed published scripts on a different network" $
      forM_ publishedScriptsNetworks $ \(network, matchingNetworkId) -> do
        let networkId = case matchingNetworkId of
              Mainnet -> Testnet (NetworkMagic 1)
              Testnet{} -> Mainnet
            chainCfg =
              Cardano
                defaultCardanoChainConfig
                  { hydraScriptsTxId = reverse (networkTxIds network)
                  , chainBackendOptions = Direct defaultDirectOptions{networkId = networkId}
                  }
        parseRunConfig (defaultRunOptions{chainConfig = chainCfg})
          `shouldBe` Left NetworkMismatch

    it "parseRunConfig: keeps offline mode independent of hydra scripts" $ do
      let chainCfg =
            Offline
              OfflineChainConfig
                { offlineHeadSeed = "\01\00"
                , initialUTxOFile = "utxo.json"
                , ledgerGenesisFile = Nothing
                }
      parseRunConfig (defaultRunOptions{chainConfig = chainCfg})
        `shouldSatisfy` isRight

    describe "operational configuration admission" $ do
      it "requires both TLS credential paths" $ do
        parseRunConfig runnableOptions{tlsCertPath = Just "cert.pem"} `shouldBe` Left InvalidTLSCredentials
        parseRunConfig runnableOptions{tlsKeyPath = Just "key.pem"} `shouldBe` Left InvalidTLSCredentials
        parseRunConfig runnableOptions{tlsCertPath = Just "cert.pem", tlsKeyPath = Just "key.pem"} `shouldSatisfy` isRight
      it "rejects repeated peer key files without changing their pairing" $ do
        let cfg = defaultCardanoChainConfig{hydraScriptsTxId = [testTxId], cardanoVerificationKeys = ["a.cardano", "b.cardano"]}
        parseRunConfig runnableOptions{hydraVerificationKeys = ["a.hydra", "a.hydra"], chainConfig = Cardano cfg} `shouldBe` Left DuplicatePeerKeys
      it "rejects a decoded zero operational contestation period" $
        parseRunConfig runnableOptions{chainConfig = Cardano defaultCardanoChainConfig{hydraScriptsTxId = [testTxId], contestationPeriod = UnsafeContestationPeriod 0}} `shouldSatisfy` isLeft
      it "rejects negative API timeouts" $
        parseRunConfig runnableOptions{apiTransactionTimeout = -1} `shouldSatisfy` isLeft
      it "preserves zero as an immediate API timeout" $
        parseRunConfig runnableOptions{apiTransactionTimeout = 0} `shouldSatisfy` isRight
      it "renders and parses the genesis starting point" $ do
        let options = runnableOptions{chainConfig = Cardano defaultCardanoChainConfig{startChainFrom = Just ChainPointAtGenesis}}
        toArgs options `shouldParse` Run options

    it "parses with default values" $
      [] `shouldParse` Run defaultRunOptions

    it "parses --listen option given valid IPv4 and IPv6 addresses and ports" $ do
      ["--listen", "127.0.0.1:5001"]
        `shouldParse` Run defaultRunOptions{listen = Host "127.0.0.1" 5001}
      -- TODO: Restore with https://hackage.haskell.org/package/IPv6Addr-2.0.6/docs/Text-IPv6Addr.html
      -- ["--listen", "2001:db8:11e:c00::101:5001"]
      --   `shouldParse` Run defaultRunOptions{listen = Host "2001:db8:11e:c00::101" 5001}
      ["--listen", "0.0.0.0:5001"]
        `shouldParse` Run defaultRunOptions{listen = Host "0.0.0.0" 5001}
      shouldNotParse ["--listen", "0.0.0"]
    -- shouldNotParse ["--listen", "2001:db8:11e:c00:101"]

    it "parses --advertise option given valid IPv4 and IPv6 addresses and ports" $ do
      ["--advertise", "127.0.0.1:5001"]
        `shouldParse` Run defaultRunOptions{advertise = Just $ Host "127.0.0.1" 5001}
      -- TODO: Restore with https://hackage.haskell.org/package/IPv6Addr-2.0.6/docs/Text-IPv6Addr.html
      -- ["--advertise", "2001:db8:11e:c00::101:5001"]
      --   `shouldParse` Run defaultRunOptions{advertise = Just $ Host "2001:db8:11e:c00::101" 5001}
      ["--advertise", "0.0.0.0:5001"]
        `shouldParse` Run defaultRunOptions{advertise = Just $ Host "0.0.0.0" 5001}
      shouldNotParse ["--advertise", "0.0.0"]
    -- shouldNotParse ["--advertise", "2001:db8:11e:c00:101"]

    -- TODO(SN): Move these examples rather into a 'instance Read Host' test and
    -- only check for correct format / wiring here using a single test case This
    -- became evident when realizing that the 'hydra-tui' is also relying on this
    -- Read instance for parsing, but in a different command line flag.
    it "parses --peer `<host>:<port>` option" $ do
      ["--peer", "1.2.3.4:4567"]
        `shouldParse` Run defaultRunOptions{peers = [Host "1.2.3.4" 4567]}
      ["--peer", "1.2.3.4:4567", "--peer", "1.2.3.5:4568"]
        `shouldParse` Run defaultRunOptions{peers = [Host "1.2.3.4" 4567, Host "1.2.3.5" 4568]}
      ["--peer", "foo.com:4567"]
        `shouldParse` Run defaultRunOptions{peers = [Host "foo.com" 4567]}
      shouldNotParse ["--peer", "foo.com:456789"]
    it "does parse --peer given ipv6 addresses" $ do
      pendingWith "we do not support it"
      ["--peer", ":::1:4567"]
        `shouldParse` Run defaultRunOptions{peers = [Host ":::1" 4567]}

    it "shows --peer help in terms of parties, not maximum peers" $ do
      case parseHydraCommandFromArgs ["--help"] of
        Failure theFailure -> do
          let (msg, _exitCode) = renderFailure theFailure "hydra-node"
          msg `shouldContain` "--peer"
          msg `shouldContain` ("at most " <> show maximumNumberOfParties <> " parties")
          msg `shouldContain` "mirror nodes"
          msg `shouldNotContain` (show maximumNumberOfParties <> " peers")
        _ ->
          failure "expected help output"

    it "parses --monitoring-host option given valid IP addresses" $ do
      []
        `shouldParse` Run defaultRunOptions{monitoringHost = "127.0.0.1"}
      ["--monitoring-host", "0.0.0.0"]
        `shouldParse` Run defaultRunOptions{monitoringHost = "0.0.0.0"}
      shouldNotParse ["--monitoring-host", "not-an-ip"]

    it "parses --monitoring-port option given valid port number" $ do
      []
        `shouldParse` Run defaultRunOptions{monitoringPort = Nothing}
      ["--monitoring-port", "12345"]
        `shouldParse` Run defaultRunOptions{monitoringPort = Just 12345}
      ["--monitoring-port", "65535"]
        `shouldParse` Run defaultRunOptions{monitoringPort = Just 65535}

    it "flag --version returns version with base version from cabal" $ do
      case parseHydraCommandFromArgs ["--version"] of
        Failure theFailure ->
          let (v, _ExitCode) = renderFailure theFailure "test"
           in v
                `shouldSatisfy` (=~ ("[0-9]+\\.[0-9]+\\.[0-9]+(:?-[a-zA-Z0-9]+)" :: String))
        _ -> failure "expected a version but did get something else"
    it "parses --hydra-verification-key option as a filepath" $ do
      ["--hydra-verification-key", "./alice.vk"]
        `shouldParse` Run defaultRunOptions{hydraVerificationKeys = ["./alice.vk"]}
      ["--hydra-verification-key", "/foo"]
        `shouldParse` Run defaultRunOptions{hydraVerificationKeys = ["/foo"]}
      ["--hydra-verification-key", "bar"]
        `shouldParse` Run defaultRunOptions{hydraVerificationKeys = ["bar"]}
      ["--hydra-verification-key", "alice.vk", "--hydra-verification-key", "bob.vk"]
        `shouldParse` Run defaultRunOptions{hydraVerificationKeys = ["alice.vk", "bob.vk"]}

    it "parses --hydra-signing-key option as a filepath" $
      ["--hydra-signing-key", "./alice.sk"]
        `shouldParse` Run defaultRunOptions{hydraSigningKey = "./alice.sk"}

    it "parses --testnet-magic option as a number" $ do
      shouldNotParse ["--testnet-magic", "abc"]
      ["--testnet-magic", "0"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  ( defaultCardanoChainConfig
                      & #chainBackendOptions
                        .~ Direct
                          DirectOptions
                            { networkId = Testnet (NetworkMagic 0)
                            , nodeSocket = nodeSocket defaultDirectOptions
                            }
                  )
            }
      ["--testnet-magic", "-1"] -- Word32 overflow expected
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  ( defaultCardanoChainConfig
                      & #chainBackendOptions
                        .~ Direct
                          DirectOptions
                            { networkId = Testnet (NetworkMagic 4294967295)
                            , nodeSocket = nodeSocket defaultDirectOptions
                            }
                  )
            }
      ["--testnet-magic", "123"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  ( defaultCardanoChainConfig
                      & #chainBackendOptions
                        .~ Direct
                          DirectOptions
                            { networkId = Testnet (NetworkMagic 123)
                            , nodeSocket = nodeSocket defaultDirectOptions
                            }
                  )
            }

    it "parses --mainnet option" $ do
      ["--node-id", "hydra-node-1", "--mainnet"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  ( defaultCardanoChainConfig
                      & #chainBackendOptions
                        .~ Direct
                          DirectOptions
                            { networkId = Mainnet
                            , nodeSocket = nodeSocket defaultDirectOptions
                            }
                  )
            }

    it "parses --persistence-rotate-after option as a positive number" $ do
      let defaultWithRotateAfter rotateAfterX =
            Run
              defaultRunOptions
                { persistenceRotateAfter = Just rotateAfterX
                }
      shouldNotParse ["--persistence-rotate-after", "-1"]
      shouldNotParse ["--persistence-rotate-after", "0"]
      ["--persistence-rotate-after", "1"] `shouldParse` defaultWithRotateAfter (fromJust $ mkRotationConfig 1)

    it "parses --contestation-period option as a number of seconds" $ do
      let defaultWithContestationPeriod cp =
            Run
              defaultRunOptions
                { chainConfig =
                    Cardano
                      defaultCardanoChainConfig
                        { contestationPeriod = cp
                        , unsyncedPeriod = Nothing
                        }
                }
      shouldNotParse ["--contestation-period", "3"]
      shouldNotParse ["--contestation-period", "abc"]
      shouldNotParse ["--contestation-period", "s"]
      shouldNotParse ["--contestation-period", "-1"]
      shouldNotParse ["--contestation-period", "0s"]
      shouldNotParse ["--contestation-period", "00s"]
      ["--contestation-period", "1s"] `shouldParse` defaultWithContestationPeriod 1
      shouldNotParse ["--contestation-period", "-1s"]
      ["--contestation-period", "300s"] `shouldParse` defaultWithContestationPeriod 300

    it "parses --deposit-period option as a number of seconds" $ do
      let defaultWithDepositPeriod depositPeriod =
            Run
              defaultRunOptions
                { chainConfig = Cardano defaultCardanoChainConfig{depositPeriod}
                }
      shouldNotParse ["--deposit-period", "abc"]
      shouldNotParse ["--deposit-period", "s"]
      shouldNotParse ["--deposit-period", "-1"]
      ["--deposit-period", "0s"] `shouldParse` defaultWithDepositPeriod 0
      ["--deposit-period", "00s"] `shouldParse` defaultWithDepositPeriod 0
      ["--deposit-period", "1s"] `shouldParse` defaultWithDepositPeriod 1
      shouldNotParse ["--deposit-period", "-1s"]
      ["--deposit-period", "300s"] `shouldParse` defaultWithDepositPeriod 300
      shouldNotParse ["--deposit-period", "0.0005s"]

    it "parses --deposit-activation option as a number of seconds" $ do
      let defaultWithDepositActivation seconds =
            Run
              defaultRunOptions
                { chainConfig = Cardano defaultCardanoChainConfig{depositActivation = fromJust $ ActivationDelay.fromNominalDiffTime seconds}
                }
      shouldNotParse ["--deposit-activation", "abc"]
      shouldNotParse ["--deposit-activation", "s"]
      shouldNotParse ["--deposit-activation", "-1"]
      ["--deposit-activation", "0s"] `shouldParse` defaultWithDepositActivation 0
      ["--deposit-activation", "00s"] `shouldParse` defaultWithDepositActivation 0
      ["--deposit-activation", "1s"] `shouldParse` defaultWithDepositActivation 1
      shouldNotParse ["--deposit-activation", "-1s"]
      ["--deposit-activation", "300s"] `shouldParse` defaultWithDepositActivation 300
      -- NOTE: Unlike --deposit-period, this never reaches a datum by itself.
      ["--deposit-activation", "0.0005s"] `shouldParse` defaultWithDepositActivation 0.0005

    it "parses --api-transaction-timeout option as a number of seconds" $ do
      let defaultWithApiTransactionTimeout apiTransactionTimeout =
            Run
              defaultRunOptions
                { apiTransactionTimeout
                }
      shouldNotParse ["--api-transaction-timeout", "3"]
      shouldNotParse ["--api-transaction-timeout", "1.5"]
      shouldNotParse ["--api-transaction-timeout", "abc"]
      shouldNotParse ["--api-transaction-timeout", "s"]
      shouldNotParse ["--api-transaction-timeout", "-1"]
      -- shouldNotParse ["--api-transaction-timeout", "-1s"]
      ["--api-transaction-timeout", "0s"] `shouldParse` defaultWithApiTransactionTimeout 0
      ["--api-transaction-timeout", "1s"] `shouldParse` defaultWithApiTransactionTimeout 1
      ["--api-transaction-timeout", "-1s"] `shouldParse` defaultWithApiTransactionTimeout (-1)
      ["--api-transaction-timeout", "300s"] `shouldParse` defaultWithApiTransactionTimeout 300

    it "parses --mainnet flag" $ do
      ["--mainnet"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  ( defaultCardanoChainConfig
                      & #chainBackendOptions
                        .~ Direct
                          DirectOptions
                            { networkId = Mainnet
                            , nodeSocket = nodeSocket defaultDirectOptions
                            }
                  )
            }

    it "parses --node-socket as a filepath" $
      ["--node-socket", "foo.sock"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  ( defaultCardanoChainConfig
                      & #chainBackendOptions
                        .~ Direct
                          DirectOptions
                            { networkId = networkId defaultDirectOptions
                            , nodeSocket = "foo.sock"
                            }
                  )
            }

    it "parses --cardano-signing-key option as a filepath" $
      ["--cardano-signing-key", "./alice-cardano.sk"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  (defaultCardanoChainConfig & #cardanoSigningKey .~ "./alice-cardano.sk")
            }

    it "parses --cardano-verification-key option as a filepath" $
      ["--cardano-verification-key", "./alice-cardano.vk"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  (defaultCardanoChainConfig & #cardanoVerificationKeys .~ ["./alice-cardano.vk"])
            }

    it "parses --ledger-protocol-parameters-file as a filepath" $
      ["--ledger-protocol-parameters", "my-custom-protocol-parameters.json"]
        `shouldParse` Run
          defaultRunOptions
            { ledgerConfig =
                defaultLedgerConfig
                  { cardanoLedgerProtocolParametersFile = "my-custom-protocol-parameters.json"
                  }
            }

    it "parses --start-chain-from as a pair of slot number and block header hash" $ do
      ["--start-chain-from", "1000.0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  defaultCardanoChainConfig
                    { startChainFrom =
                        Just $
                          ChainPoint 1000 $
                            fromString "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
                    }
            }

    it "parses --start-chain-from 0 as starting from genesis" $
      ["--start-chain-from", "0"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig = Cardano defaultCardanoChainConfig{startChainFrom = Just ChainPointAtGenesis}
            }

    prop "parses --hydra-scripts-tx-id as a tx id" $ \(txIds :: NonEmpty TxId) -> do
      let lineToParse = intercalate "," $ toString . serialiseToRawBytesHexText <$> toList txIds
      ["--hydra-scripts-tx-id", lineToParse]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig = Cardano defaultCardanoChainConfig{hydraScriptsTxId = toList txIds}
            }

    it "parses --network into published script transaction ids" $
      forM_ publishedScriptsNetworks $ \(network, _networkId) ->
        ["--network", network]
          `shouldParse` Run
            defaultRunOptions
              { chainConfig = Cardano defaultCardanoChainConfig{hydraScriptsTxId = networkTxIds network}
              }

    it "rejects --blockfrost without --blockfrost-url once validated" $ do
      -- The URL may still come from a config file, so parsing accepts it and
      -- validation of the merged options rejects it.
      case parseHydraCommandFromArgs ["--blockfrost", "blockfrost-project.txt"] of
        Success (Run opts) -> parseRunConfig opts `shouldBe` Left BlockfrostUrlMissing
        other -> failure $ "Unexpected parse result " <> show other
      shouldNotParse ["--blockfrost", "blockfrost-project.txt", "--blockfrost-url", ""]

    it "parses --blockfrost-url together with --blockfrost" $
      ["--blockfrost", "key.txt", "--blockfrost-url", "https://example.org/prefix"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  ( defaultCardanoChainConfig
                      & #chainBackendOptions
                        .~ Blockfrost BlockfrostOptions{projectPath = "key.txt", baseUrl = "https://example.org/prefix"}
                  )
            }

    it "uses the default project file when only --blockfrost-url is given" $
      ["--blockfrost-url", "https://example.org"]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Cardano
                  ( defaultCardanoChainConfig
                      & #chainBackendOptions
                        .~ Blockfrost BlockfrostOptions{projectPath = "blockfrost-project.txt", baseUrl = "https://example.org"}
                  )
            }

    it "switches to offline mode when using --offline-head-seed and --initial-utxo" $
      mconcat
        [ ["--offline-head-seed", "0100"]
        , ["--initial-utxo", "some-file"]
        ]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Offline
                  OfflineChainConfig
                    { offlineHeadSeed = "\01\00"
                    , initialUTxOFile = "some-file"
                    , ledgerGenesisFile = Nothing
                    }
            }

    it "requires --offline-head-seed and --initial-utxo for offline mode" $ do
      shouldNotParse ["--offline-head-seed", "not-hex"]
      shouldNotParse ["--initial-utxo", "utxo.json"]

    it "parses --ledger-genesis in offline mode" $
      mconcat
        [ ["--offline-head-seed", "0001"]
        , ["--initial-utxo", "some-file"]
        , ["--ledger-genesis", "genesis-file"]
        ]
        `shouldParse` Run
          defaultRunOptions
            { chainConfig =
                Offline
                  OfflineChainConfig
                    { offlineHeadSeed = "\00\01"
                    , initialUTxOFile = "some-file"
                    , ledgerGenesisFile = Just "genesis-file"
                    }
            }

    describe "publish-scripts sub-command" $ do
      it "parses without any options" $
        [ "publish-scripts"
        ]
          `shouldParse` Publish defaultPublishOptions

      it "parses with some missing option (1)" $
        mconcat
          [ ["publish-scripts"]
          , ["--node-socket", "foo"]
          , ["--mainnet"]
          ]
          `shouldParse` Publish
            ( defaultPublishOptions
                & #chainBackendOptions
                  .~ Direct
                    DirectOptions
                      { networkId = Mainnet
                      , nodeSocket = "foo"
                      }
            )

      it "parses with some missing option (2)" $
        mconcat
          [ ["publish-scripts"]
          , ["--testnet-magic", "42"]
          , ["--cardano-signing-key", "foo"]
          ]
          `shouldParse` Publish defaultPublishOptions{chainBackendOptions = Direct defaultDirectOptions{networkId = Testnet (NetworkMagic 42)}, publishSigningKey = "foo"}

      it "parses with some missing option (3)" $
        mconcat
          [ ["publish-scripts"]
          , ["--node-socket", "foo"]
          , ["--cardano-signing-key", "foo"]
          ]
          `shouldParse` Publish defaultPublishOptions{chainBackendOptions = Direct defaultDirectOptions{nodeSocket = "foo"}, publishSigningKey = "foo"}

      it "should parse using testnet and all options" $
        mconcat
          [ ["publish-scripts"]
          , ["--node-socket", "foo"]
          , ["--testnet-magic", "42"]
          , ["--cardano-signing-key", "bar"]
          ]
          `shouldParse` Publish
            defaultPublishOptions
              { chainBackendOptions = Direct defaultDirectOptions{nodeSocket = "foo", networkId = Testnet (NetworkMagic 42)}
              , publishSigningKey = "bar"
              }

      it "should parse using mainnet and all options" $
        mconcat
          [ ["publish-scripts"]
          , ["--node-socket", "baz"]
          , ["--mainnet"]
          , ["--cardano-signing-key", "crux"]
          ]
          `shouldParse` Publish
            defaultPublishOptions
              { chainBackendOptions = Direct defaultDirectOptions{nodeSocket = "baz", networkId = Mainnet}
              , publishSigningKey = "crux"
              }

      it "should reject blockfrost without a base url" $
        mconcat
          [ ["publish-scripts"]
          , ["--blockfrost", "baz"]
          ]
          `shouldFailWith` missingBlockfrostUrlError

      it "should parse using blockfrost with a base url" $
        mconcat
          [ ["publish-scripts"]
          , ["--blockfrost", "baz"]
          , ["--blockfrost-url", "http://localhost:3000"]
          ]
          `shouldParse` Publish
            ( PublishOptions
                { chainBackendOptions =
                    Blockfrost
                      BlockfrostOptions
                        { projectPath = "baz"
                        , baseUrl = "http://localhost:3000"
                        }
                , publishSigningKey = "cardano.sk"
                }
            )
    describe "gen-hydra-keys sub-command" $ do
      it "should be able to parse gen-hydra-keys sub-command" $
        mconcat
          [ ["gen-hydra-key"]
          , ["--output-file", "foo"]
          ]
          `shouldParse` GenHydraKey GenerateKeyPair{outputFile = "foo"}

      it "should parse gen-hydra-keys without the output-file flag using default file name" $
        ["gen-hydra-key"] `shouldParse` GenHydraKey GenerateKeyPair{outputFile = "hydra-key"}

    roundtripAndGoldenSpecs (Proxy @RunOptions)

    prop "roundtrip parsing & printing" $
      forAll arbitrary canRoundtripRunOptionsAndPrettyPrinting

    it "roundtrips a Blockfrost base url through toArgs" blockfrostBaseUrlRoundtrips

-- | The generator produces a single set of Blockfrost options, so this covers
-- another project file and base URL through 'toArgs' explicitly.
blockfrostBaseUrlRoundtrips :: Property
blockfrostBaseUrlRoundtrips =
  canRoundtripRunOptionsAndPrettyPrinting
    defaultRunOptions
      { chainConfig =
          Cardano
            ( defaultCardanoChainConfig
                & #chainBackendOptions
                  .~ Blockfrost BlockfrostOptions{projectPath = "key.txt", baseUrl = "https://example.org"}
            )
      }

canRoundtripRunOptionsAndPrettyPrinting :: RunOptions -> Property
canRoundtripRunOptionsAndPrettyPrinting opts =
  let args = toArgs opts
   in counterexample ("args:  " <> show args) $
        case parseHydraCommandFromArgs args of
          Success cmd -> cmd === Run opts
          err -> property False & counterexample ("error : " <> show err)

shouldParse :: HasCallStack => [String] -> Command -> Expectation
shouldParse args cmd =
  case parseHydraCommandFromArgs args of
    Success a -> a `shouldBe` cmd
    err -> failure (show err)

-- | Parsing fails and the rendered error contains the given message.
shouldFailWith :: HasCallStack => [String] -> String -> Expectation
shouldFailWith args expected =
  case parseHydraCommandFromArgs args of
    Failure theFailure -> fst (renderFailure theFailure "hydra-node") `shouldContain` expected
    other -> failure $ "Unexpected parse result " <> show other

missingBlockfrostUrlError :: String
missingBlockfrostUrlError =
  "--blockfrost needs --blockfrost-url. For Blockfrost itself use \
  \https://cardano-<network>.blockfrost.io (mainnet, preprod or preview)"

shouldNotParse :: HasCallStack => [String] -> Expectation
shouldNotParse args =
  case parseHydraCommandFromArgs args of
    Success a -> failure $ "Unexpected successful parse to " <> show a
    Failure _ -> pure ()
    CompletionInvoked _ -> failure "Unexpected completion invocation"
