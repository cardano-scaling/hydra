{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Hydra.Options (
  module Hydra.Options,
  ParserResult (..),
  renderFailure,
  RotationConfig,
  mkRotationConfig,
  rotationInterval,
) where

import Hydra.Prelude

import Control.Arrow (left)
import Control.Lens ((?~))
import Data.Aeson (Value (Object, String), withObject, (.:))
import Data.Aeson.Lens (atKey)

import Control.Tracer.JSON (Verbosity (..))
import Data.ByteString.Char8 qualified as BSC
import Data.EventSource.Rotation (RotationConfig, mkRotationConfig, rotationInterval)
import Data.IP (IP (IPv4), toIPv4)
import Data.List (nub)
import Data.Set qualified as Set
import Data.Text (unpack)
import Data.Text qualified as T
import Data.Version (showVersion)
import Hydra.Cardano.Api (
  ChainPoint (..),
  File (..),
  NetworkId (..),
  NetworkMagic (..),
  SlotNo (..),
  SocketPath,
  TxId (..),
  deserialiseFromRawBytesHex,
  serialiseToRawBytesHexText,
 )
import Hydra.Chain (maximumNumberOfParties)
import Hydra.Contract qualified as Contract
import Hydra.Ledger.Cardano ()
import Hydra.Network (Host (..), NodeId (NodeId), PortNumber, WhichEtcd (..), readHost, readPort, showHost)
import Hydra.NetworkVersions (hydraNodeVersion, parseNetworkTxIds, publishedScriptsNetworks)
import Hydra.Node.ActivationDelay (ActivationDelay)
import Hydra.Node.ActivationDelay qualified as ActivationDelay
import Hydra.Node.ApiTransactionTimeout (ApiTransactionTimeout (..))
import Hydra.Node.UnsyncedPeriod (UnsyncedPeriod (..), defaultUnsyncedPeriodFor)
import Hydra.Tx.ContestationPeriod (ContestationPeriod, fromNominalDiffTime)
import Hydra.Tx.DepositPeriod (DepositPeriod (..))
import Hydra.Tx.DepositPeriod qualified as DepositPeriod
import Hydra.Tx.HeadId (HeadSeed)
import Options.Applicative (
  ParseError (ErrorMsg),
  Parser,
  ParserInfo,
  ParserResult (..),
  auto,
  command,
  completer,
  defaultPrefs,
  eitherReader,
  execParserPure,
  flag,
  flag',
  footer,
  fullDesc,
  handleParseResult,
  header,
  help,
  helper,
  hsubparser,
  info,
  infoOption,
  listCompleter,
  long,
  maybeReader,
  metavar,
  option,
  parserFailure,
  progDesc,
  progDescDoc,
  renderFailure,
  short,
  showDefault,
  strOption,
  value,
 )
import Options.Applicative.Builder (str)
import Options.Applicative.Help (vsep)

data Command
  = Run RunOptions
  | Publish PublishOptions
  | GenHydraKey GenerateKeyPair
  deriving stock (Show, Eq)

-- | Subcommand names recognized by 'commandParser'.
--
-- Derived from the same string literals used to register the subcommands
-- below, so that 'Main.hs' can't drift out of sync with the parser when a
-- new subcommand is added.
subcommandNames :: [String]
subcommandNames = [publishScriptsName, genHydraKeyName]

publishScriptsName :: String
publishScriptsName = "publish-scripts"

genHydraKeyName :: String
genHydraKeyName = "gen-hydra-key"

commandParser :: Parser Command
commandParser =
  subcommands
    <|> Run <$> runOptionsParser
 where
  subcommands =
    hsubparser $
      publishScriptsCommand
        <> genHydraKeyCommand

  publishScriptsCommand =
    command
      publishScriptsName
      ( info
          (Publish <$> publishOptionsParser)
          ( fullDesc
              <> progDescDoc
                ( Just $
                    vsep
                      [ "Publish Hydra's Plutus scripts on chain to be used"
                      , "by the hydra-node as --hydra-script-tx-id."
                      , ""
                      , " ┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓ "
                      , " ┃              ⚠ WARNING ⚠              ┃ "
                      , " ┣═══════════════════════════════════════┫ "
                      , " ┃    This costs money. About 50 Ada.    ┃ "
                      , " ┃ Spent using the provided signing key. ┃ "
                      , " ┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛ "
                      ]
                )
              <> footer
                "The command outputs the transaction id (in base16) \
                \of the publishing transaction. This transaction id \
                \can then be passed onto '--hydra-scripts-tx-id' to \
                \start a hydra-node using the referenced scripts."
          )
      )

  genHydraKeyCommand =
    command
      genHydraKeyName
      ( info
          (GenHydraKey . GenerateKeyPair <$> outputFileParser)
          (progDesc "Generate a pair of Hydra signing/verification keys (off-chain keys).")
      )

data PublishOptions = PublishOptions
  { chainBackendOptions :: ChainBackendOptions
  , publishSigningKey :: FilePath
  }
  deriving stock (Show, Eq, Generic)

defaultDirectOptions :: DirectOptions
defaultDirectOptions =
  DirectOptions
    { networkId = Testnet (NetworkMagic 42)
    , nodeSocket = "node.socket"
    }

data ChainBackendOptions
  = Direct DirectOptions
  | Blockfrost BlockfrostOptions
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

data DirectOptions = DirectOptions
  { networkId :: NetworkId
  -- ^ Network identifier to which we expect to connect.
  , nodeSocket :: SocketPath
  -- ^ Path to a domain socket used to connect to the server.
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

data BlockfrostOptions = BlockfrostOptions
  { projectPath :: FilePath
  -- ^ File with the project id, sent whole as the @project_id@ header.
  , baseUrl :: String
  -- ^ Base URL of the Blockfrost API or a compatible one, without the
  -- @/api/v0@ suffix, for example @https://cardano-preprod.blockfrost.io@.
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

-- | The base URL has no default. It is empty here, which stands for a URL set
-- neither by @--blockfrost-url@ nor by @base-url@ in a config file. For @run@,
-- Operational parsing rejects it on the effective options, after a config
-- file and the command line are merged; for @publish-scripts@,
-- 'parseHydraCommandFromArgs' rejects it.
defaultBlockfrostOptions :: BlockfrostOptions
defaultBlockfrostOptions =
  BlockfrostOptions
    { projectPath = "blockfrost-project.txt"
    , baseUrl = ""
    }

publishOptionsParser :: Parser PublishOptions
publishOptionsParser =
  PublishOptions <$> chainBackendOptionsParser <*> cardanoSigningKeyFileParser

data RunOptions = RunOptions
  { verbosity :: Verbosity
  , nodeId :: NodeId
  , listen :: Host
  , advertise :: Maybe Host
  , peers :: [Host]
  , apiHost :: IP
  , apiPort :: PortNumber
  , tlsCertPath :: Maybe FilePath
  , tlsKeyPath :: Maybe FilePath
  , monitoringHost :: IP
  , monitoringPort :: Maybe PortNumber
  , hydraSigningKey :: FilePath
  , hydraVerificationKeys :: [FilePath]
  , persistenceDir :: FilePath
  , persistenceRotateAfter :: Maybe RotationConfig
  , chainConfig :: ChainConfig
  , ledgerConfig :: LedgerConfig
  , whichEtcd :: WhichEtcd
  , apiTransactionTimeout :: ApiTransactionTimeout
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Default options as they should also be provided by 'runOptionsParser'.
defaultRunOptions :: RunOptions
defaultRunOptions =
  RunOptions
    { verbosity = Verbose "HydraNode"
    , nodeId = NodeId "hydra-node-1"
    , listen = Host "0.0.0.0" 5001
    , advertise = Nothing
    , peers = []
    , apiHost = localhost
    , apiPort = 4001
    , tlsCertPath = Nothing
    , tlsKeyPath = Nothing
    , monitoringHost = localhost
    , monitoringPort = Nothing
    , hydraSigningKey = "hydra.sk"
    , hydraVerificationKeys = []
    , persistenceDir = "./"
    , persistenceRotateAfter = Nothing
    , chainConfig = Cardano defaultCardanoChainConfig
    , ledgerConfig = defaultLedgerConfig
    , whichEtcd = EmbeddedEtcd
    , apiTransactionTimeout = 300
    }
 where
  localhost = IPv4 $ toIPv4 [127, 0, 0, 1]

-- | Parser for running the cardano-node with all its 'RunOptions'.
runOptionsParser :: Parser RunOptions
runOptionsParser =
  RunOptions
    <$> verbosityParser
    <*> nodeIdParser
    <*> listenParser
    <*> optional advertiseParser
    <*> many peerParser
    <*> apiHostParser
    <*> apiPortParser
    <*> optional tlsCertPathParser
    <*> optional tlsKeyPathParser
    <*> monitoringHostParser
    <*> optional monitoringPortParser
    <*> hydraSigningKeyFileParser
    <*> many hydraVerificationKeyFileParser
    <*> persistenceDirParser
    <*> optional persistenceRotateAfterParser
    <*> chainConfigParser
    <*> ledgerConfigParser
    <*> whichEtcdParser
    <*> apiTransactionTimeoutParser
      -- Consume --config FILE so it appears in --help and is accepted by the
      -- parser.  The value is stripped from argv before this parser runs (see
      -- Main.hs), so this is purely for documentation purposes.
      <* optional configFileParser

configFileParser :: Parser FilePath
configFileParser =
  strOption
    ( long "config"
        <> metavar "FILE"
        <> help
          "Path to a YAML configuration file. \
          \CLI flags take precedence over values in the file."
    )

whichEtcdParser :: Parser WhichEtcd
whichEtcdParser =
  flag
    EmbeddedEtcd
    SystemEtcd
    ( long "use-system-etcd"
        <> help "Use the `etcd` binary found on the path instead of the embedded one."
    )

chainConfigParser :: Parser ChainConfig
chainConfigParser =
  Cardano <$> cardanoChainConfigParser
    <|> Offline <$> offlineChainConfigParser

chainBackendOptionsParser :: Parser ChainBackendOptions
chainBackendOptionsParser = directOptionsParser <|> blockfrostOptionsParser
 where
  directOptionsParser =
    fmap Direct $
      DirectOptions
        <$> networkIdParser
        <*> nodeSocketParser

  blockfrostOptionsParser =
    fmap Blockfrost $
      BlockfrostOptions
        <$> blockfrostProjectPathParser
        <*> blockfrostBaseUrlParser

newtype GenerateKeyPair = GenerateKeyPair
  { outputFile :: FilePath
  }
  deriving stock (Eq, Show)

outputFileParser :: Parser FilePath
outputFileParser =
  strOption
    ( long "output-file"
        <> metavar "FILE"
        <> value "hydra-key"
        <> help "Basename of files to generate key-pair into. Signing key will be suffixed '.sk' and verification key '.vk'"
    )

newtype LedgerConfig = CardanoLedgerConfig
  { cardanoLedgerProtocolParametersFile :: FilePath
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

defaultLedgerConfig :: LedgerConfig
defaultLedgerConfig =
  CardanoLedgerConfig
    { cardanoLedgerProtocolParametersFile = "protocol-parameters.json"
    }

ledgerConfigParser :: Parser LedgerConfig
ledgerConfigParser =
  CardanoLedgerConfig
    <$> cardanoLedgerProtocolParametersParser

cardanoLedgerProtocolParametersParser :: Parser FilePath
cardanoLedgerProtocolParametersParser = fromMaybe "protocol-parameters.json" <$> optional providedCardanoLedgerProtocolParametersParser

providedCardanoLedgerProtocolParametersParser :: Parser FilePath
providedCardanoLedgerProtocolParametersParser =
  strOption
    ( long "ledger-protocol-parameters"
        <> metavar "FILE"
        <> help
          "Path to protocol parameters used in the Hydra Head. \
          \See manual how to configure this."
    )

data ChainConfig
  = Offline OfflineChainConfig
  | Cardano CardanoChainConfig
  deriving stock (Eq, Show, Generic)

instance ToJSON ChainConfig where
  toJSON = \case
    Offline cfg -> toJSON cfg & atKey "tag" ?~ String "OfflineChainConfig"
    Cardano cfg -> toJSON cfg & atKey "tag" ?~ String "CardanoChainConfig"

instance FromJSON ChainConfig where
  parseJSON =
    withObject "ChainConfig" $ \o ->
      o .: "tag" >>= \case
        "OfflineChainConfig" -> Offline <$> parseJSON (Object o)
        "CardanoChainConfig" -> Cardano <$> parseJSON (Object o)
        tag -> fail $ "unexpected tag " <> tag

data OfflineChainConfig = OfflineChainConfig
  { offlineHeadSeed :: HeadSeed
  -- ^ Manually provided seed of the offline head.
  , initialUTxOFile :: FilePath
  -- ^ Path to a json encoded starting 'UTxO' for the offline-mode head.
  , ledgerGenesisFile :: Maybe FilePath
  -- ^ Path to a shelley genesis file with slot lengths used by the offline-mode chain.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data CardanoChainConfig = CardanoChainConfig
  { hydraScriptsTxId :: [TxId]
  -- ^ Identifier of transaction holding the hydra scripts to use.
  , cardanoSigningKey :: FilePath
  -- ^ Path to the cardano signing key of the internal wallet.
  , cardanoVerificationKeys :: [FilePath]
  -- ^ Paths to other node's verification keys.
  , startChainFrom :: Maybe ChainPoint
  -- ^ Point at which to start following the chain.
  , contestationPeriod :: ContestationPeriod
  , depositPeriod :: DepositPeriod
  , depositActivation :: ActivationDelay
  -- ^ Time a deposit must mature before it is considered active. Controls only
  -- the Inactive -> Active transition, independently of 'depositPeriod'.
  , unsyncedPeriod :: Maybe UnsyncedPeriod
  -- ^ Period of time after which we consider the node becoming unsynced with the chain.
  -- Defaults to half of the contestation period if not specified via CLI.
  , chainBackendOptions :: ChainBackendOptions
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

defaultCardanoChainConfig :: CardanoChainConfig
defaultCardanoChainConfig =
  CardanoChainConfig
    { hydraScriptsTxId = []
    , cardanoSigningKey = "cardano.sk"
    , cardanoVerificationKeys = []
    , startChainFrom = Nothing
    , contestationPeriod = defaultContestationPeriod
    , depositPeriod = defaultDepositPeriod
    , depositActivation = defaultDepositActivation
    , unsyncedPeriod = Nothing
    , chainBackendOptions = Direct defaultDirectOptions
    }

offlineChainConfigParser :: Parser OfflineChainConfig
offlineChainConfigParser =
  OfflineChainConfig
    <$> offlineHeadSeedParser
    <*> initialUTxOFileParser
    <*> ledgerGenesisFileParser

offlineHeadSeedParser :: Parser HeadSeed
offlineHeadSeedParser =
  option
    (eitherReader $ left show . deserialiseFromRawBytesHex . BSC.pack)
    ( long "offline-head-seed"
        <> metavar "HEX"
        <> help "Offline mode: Hexadecimal seed bytes to derive the offline head id from. Needs to be consistent across the hydra-node instances."
    )

initialUTxOFileParser :: Parser FilePath
initialUTxOFileParser = fromMaybe "utxo.json" <$> optional providedInitialUTxOFileParser

providedInitialUTxOFileParser :: Parser FilePath
providedInitialUTxOFileParser =
  option
    str
    ( long "initial-utxo"
        <> metavar "FILE"
        <> help "Offline mode: File containing initial UTxO for the L2 ledger in offline mode."
    )

ledgerGenesisFileParser :: Parser (Maybe FilePath)
ledgerGenesisFileParser =
  option
    (optional str)
    ( long "ledger-genesis"
        <> metavar "FILE"
        <> value Nothing
        <> showDefault
        <> help "Offline mode: File containing shelley genesis parameters for the simulated L1 chain in offline mode."
    )

cardanoChainConfigParser :: Parser CardanoChainConfig
cardanoChainConfigParser =
  mkCardanoChainConfig
    <$> ((hydraScriptsTxIdsParser <|> many hydraScriptsTxIdParser) <|> hydraScriptsDefaultParser)
    <*> cardanoSigningKeyFileParser
    <*> many cardanoVerificationKeyFileParser
    <*> optional startChainFromParser
    <*> contestationPeriodParser
    <*> depositPeriodParser
    <*> depositActivationParser
    <*> optional unsyncedPeriodParser
    <*> chainBackendOptionsParser
 where
  mkCardanoChainConfig hydraScriptsTxId cardanoSigningKey cardanoVerificationKeys startChainFrom contestationPeriod depositPeriod depositActivation maybeUnsyncedPeriod chainBackendOptions =
    CardanoChainConfig
      { hydraScriptsTxId
      , cardanoSigningKey
      , cardanoVerificationKeys
      , startChainFrom
      , contestationPeriod
      , depositPeriod
      , depositActivation
      , unsyncedPeriod = maybeUnsyncedPeriod
      , chainBackendOptions
      }

blockfrostProjectPathParser :: Parser FilePath
blockfrostProjectPathParser = fromMaybe defaultBlockfrostOptions.projectPath <$> optional providedBlockfrostProjectPathParser

providedBlockfrostProjectPathParser :: Parser FilePath
providedBlockfrostProjectPathParser =
  strOption
    ( long "blockfrost"
        <> metavar "FILE"
        <> help
          "Blockfrost project path containing the api key."
    )

blockfrostBaseUrlParser :: Parser String
blockfrostBaseUrlParser = fromMaybe defaultBlockfrostOptions.baseUrl <$> optional providedBlockfrostBaseUrlParser

providedBlockfrostBaseUrlParser :: Parser String
providedBlockfrostBaseUrlParser =
  option
    (eitherReader nonEmptyUrl)
    ( long "blockfrost-url"
        <> metavar "URL"
        <> help
          "Base URL of the Blockfrost API, without the /api/v0 suffix. Required \
          \with --blockfrost, unless the --config file sets base-url. For \
          \Blockfrost itself use \
          \https://cardano-<network>.blockfrost.io (mainnet, preprod or preview); \
          \any Blockfrost-compatible API works too, for example \
          \https://cardano-preprod.blockfrost-m1.dmtr.host. The whole content of \
          \the --blockfrost file is sent as the project_id header."
    )
 where
  nonEmptyUrl :: String -> Either String String
  nonEmptyUrl = \case
    "" -> Left "the URL must not be empty"
    url -> Right url

networkIdParser :: Parser NetworkId
networkIdParser = pMainnet <|> fmap Testnet pTestnetMagic
 where
  pMainnet :: Parser NetworkId
  pMainnet =
    flag'
      Mainnet
      ( long "mainnet"
          <> help "Use the mainnet magic id."
      )

  pTestnetMagic :: Parser NetworkMagic
  pTestnetMagic =
    NetworkMagic
      <$> option
        auto
        ( long "testnet-magic"
            <> metavar "NATURAL"
            <> value 42
            <> showDefault
            <> completer (listCompleter ["1", "2", "42"])
            <> help
              "Network identifier for a testnet to connect to. We only need to \
              \provide the magic number here. For example: '2' is the 'preview' \
              \network. See https://book.world.dev.cardano.org/environments.html for available networks."
        )

nodeSocketParser :: Parser SocketPath
nodeSocketParser = fromMaybe defaultDirectOptions.nodeSocket <$> optional providedNodeSocketParser

providedNodeSocketParser :: Parser SocketPath
providedNodeSocketParser =
  strOption
    ( long "node-socket"
        <> metavar "FILE"
        <> help
          "Filepath to local unix domain socket used to communicate with \
          \the cardano node."
    )

cardanoSigningKeyFileParser :: Parser FilePath
cardanoSigningKeyFileParser = fromMaybe defaultCardanoChainConfig.cardanoSigningKey <$> optional providedCardanoSigningKeyFileParser

providedCardanoSigningKeyFileParser :: Parser FilePath
providedCardanoSigningKeyFileParser =
  strOption
    ( long "cardano-signing-key"
        <> metavar "FILE"
        <> help
          "Cardano signing key of our hydra-node. This will be used to authorize \
          \Hydra protocol transactions for heads the node takes part in and any \
          \funds owned by this key will be used as 'fuel'."
    )

cardanoVerificationKeyFileParser :: Parser FilePath
cardanoVerificationKeyFileParser =
  option
    str
    ( long "cardano-verification-key"
        <> metavar "FILE"
        <> help
          ( "Cardano verification key of another party in the Head. Can be \
            \provided multiple times, once for each participant (current maximum limit is "
              <> show maximumNumberOfParties
              <> ")."
          )
    )

hydraSigningKeyFileParser :: Parser FilePath
hydraSigningKeyFileParser = fromMaybe "hydra.sk" <$> optional providedHydraSigningKeyFileParser

providedHydraSigningKeyFileParser :: Parser FilePath
providedHydraSigningKeyFileParser =
  option
    str
    ( long "hydra-signing-key"
        <> metavar "FILE"
        <> help "Hydra signing key used by our hydra-node."
    )

hydraVerificationKeyFileParser :: Parser FilePath
hydraVerificationKeyFileParser =
  option
    str
    ( long "hydra-verification-key"
        <> metavar "FILE"
        <> help
          ( "Hydra verification key of another party in the Head. Can be \
            \provided multiple times, once for each participant (current maximum limit is "
              <> show maximumNumberOfParties
              <> " )."
          )
    )

peerParser :: Parser Host
peerParser =
  option
    (maybeReader readHost)
    ( long "peer"
        <> short 'P'
        <> help
          ( "A peer address in the form <host>:<port>, where <host> can be an IP \
            \address or a host name. Can be provided multiple times, once for \
            \each peer. Heads currently support at most "
              <> show maximumNumberOfParties
              <> " parties; mirror nodes may also connect as peers."
          )
    )

nodeIdParser :: Parser NodeId
nodeIdParser = fromMaybe "hydra-node-1" <$> optional providedNodeIdParser

providedNodeIdParser :: Parser NodeId
providedNodeIdParser =
  option
    str
    ( long "node-id"
        <> short 'n'
        <> metavar "NODE-ID"
        <> help
          "The Hydra node identifier used on the Hydra network. It is \
          \important to have a unique identifier in order to be able to \
          \distinguish between connected peers."
    )

verbosityParser :: Parser Verbosity
verbosityParser =
  flag
    (Verbose "HydraNode")
    Quiet
    ( long "quiet"
        <> short 'q'
        <> help "Turns off logging."
    )

listenParser :: Parser Host
listenParser = fromMaybe (Host "0.0.0.0" 5001) <$> optional providedListenParser

providedListenParser :: Parser Host
providedListenParser =
  option
    auto
    ( long "listen"
        <> short 'l'
        <> metavar "HOST:PORT"
        <> help "Address and port to listen for Hydra network connections. If --advertise is not set, this will be also advertised to other peers on the network."
    )

advertiseParser :: Parser Host
advertiseParser =
  option
    auto
    ( long "advertise"
        <> metavar "HOST:PORT"
        <> help "Address and port to advertise as public endpoint to other peers on the Hydra network. If this is not set, the --listen address is used."
    )

apiHostParser :: Parser IP
apiHostParser = fromMaybe "127.0.0.1" <$> optional providedApiHostParser

providedApiHostParser :: Parser IP
providedApiHostParser =
  option
    auto
    ( long "api-host"
        <> metavar "IP"
        <> help "Listen address for incoming client API connections."
    )

apiPortParser :: Parser PortNumber
apiPortParser = fromMaybe 4001 <$> optional providedApiPortParser

providedApiPortParser :: Parser PortNumber
providedApiPortParser =
  option
    (maybeReader readPort)
    ( long "api-port"
        <> metavar "PORT"
        <> help "Listen port for incoming client API connections."
    )

tlsCertPathParser :: Parser FilePath
tlsCertPathParser =
  option
    str
    ( long "tls-cert"
        <> metavar "FILE"
        <> help
          "Path to the TLS certificate (chain). If this and --tls-key are \
          \set, the API server will expect TLS connections (WSS/HTTPS)."
    )

tlsKeyPathParser :: Parser FilePath
tlsKeyPathParser =
  option
    str
    ( long "tls-key"
        <> metavar "FILE"
        <> help
          "Path to the TLS key. If this and --tls-cert are \
          \set, the API server will expect TLS connections (WSS/HTTPS)."
    )

monitoringHostParser :: Parser IP
monitoringHostParser = fromMaybe defaultRunOptions.monitoringHost <$> optional providedMonitoringHostParser

providedMonitoringHostParser :: Parser IP
providedMonitoringHostParser =
  option
    auto
    ( long "monitoring-host"
        <> metavar "IP"
        <> help "Listen address for monitoring and metrics via prometheus."
    )

monitoringPortParser :: Parser PortNumber
monitoringPortParser =
  option
    (maybeReader readPort)
    ( long "monitoring-port"
        <> metavar "PORT"
        <> help
          "Listen port for monitoring and metrics via prometheus. If left \
          \empty, monitoring server is not started."
    )

defaultApiTransactionTimeout :: ApiTransactionTimeout
defaultApiTransactionTimeout = ApiTransactionTimeout 300

apiTransactionTimeoutParser :: Parser ApiTransactionTimeout
apiTransactionTimeoutParser = fromMaybe defaultApiTransactionTimeout <$> optional providedApiTransactionTimeoutParser

providedApiTransactionTimeoutParser :: Parser ApiTransactionTimeout
providedApiTransactionTimeoutParser =
  option
    (ApiTransactionTimeout <$> auto)
    ( long "api-transaction-timeout"
        <> metavar "SECONDS"
        <> completer (listCompleter ["3600", "7200", "43200"])
        <> help
          "Timeout for API transactions in seconds. If a transaction \
          \takes longer than this, it will be cancelled."
    )

startChainFromParser :: Parser ChainPoint
startChainFromParser =
  option
    (maybeReader readChainPoint)
    ( long "start-chain-from"
        <> metavar "SLOT.HEADER_HASH"
        <> help
          "The id of the block we want to start observing the chain from. Only \
          \used if the last known head state is older than given point. If not \
          \given and no known head state, the chain tip is used. Composed by the \
          \slot number, a separator ('.') and the hash of the block header. For \
          \example: \
          \52970883.d36a9936ae7a07f5f4bdc9ad0b23761cb7b14f35007e54947e27a1510f897f04."
    )
 where
  readChainPoint :: String -> Maybe ChainPoint
  readChainPoint = \case
    "0" -> Just ChainPointAtGenesis
    chainPointStr ->
      case T.splitOn "." (toText chainPointStr) of
        [slotNoTxt, headerHashTxt] -> do
          slotNo <- SlotNo <$> readMaybe (toString slotNoTxt)
          headerHash <-
            either (const Nothing) Just $
              deserialiseFromRawBytesHex (encodeUtf8 headerHashTxt)
          pure $ ChainPoint slotNo headerHash
        _emptyOrSingularList ->
          Nothing

hydraScriptsTxIdsParser :: Parser [TxId]
hydraScriptsTxIdsParser =
  option
    (eitherReader $ left show . parseFromHex . BSC.split ',' . BSC.pack)
    ( long "hydra-scripts-tx-id"
        <> metavar "TXID"
        <> help
          "The transactions which are expected to have published Hydra scripts as \
          \reference scripts in their outputs. You can use the 'publish-scripts' \
          \sub-command to publish scripts yourself."
    )
 where
  parseFromHex = mapM deserialiseFromRawBytesHex

hydraScriptsTxIdParser :: Parser TxId
hydraScriptsTxIdParser =
  option
    (eitherReader $ left show . deserialiseFromRawBytesHex . BSC.pack)
    ( long "hydra-scripts-tx-id"
        <> metavar "TXID"
        <> help
          "The transaction which is expected to have published Hydra scripts as \
          \reference scripts in its outputs. Note: All scripts need to be in the \
          \first 10 outputs. See release notes for pre-published versions. You \
          \can use the 'publish-scripts' sub-command to publish them yourself."
    )

hydraScriptsDefaultParser :: Parser [TxId]
hydraScriptsDefaultParser =
  option
    (eitherReader validateNetwork)
    ( long "network"
        <> metavar "NETWORK"
        <> help "Uses the last pre-published hydra scripts for the given network."
    )
 where
  validateNetwork arg
    | arg `elem` map fst publishedScriptsNetworks = parseNetworkTxIds hydraNodeVersion arg
    | otherwise = Left $ "Unknown network: " <> arg

persistenceDirParser :: Parser FilePath
persistenceDirParser = fromMaybe "./" <$> optional providedPersistenceDirParser

providedPersistenceDirParser :: Parser FilePath
providedPersistenceDirParser =
  option
    str
    ( long "persistence-dir"
        <> metavar "DIR"
        <> help
          "The directory where the Hydra Head state is stored.\
          \Do not edit these files manually!"
    )

persistenceRotateAfterParser :: Parser RotationConfig
persistenceRotateAfterParser =
  option
    (eitherReader validateRotateAfter)
    ( long "persistence-rotate-after"
        <> metavar "NATURAL"
        <> help
          "The number of Hydra events to trigger rotation (default: no rotation).\
          \Note it must be a positive number."
    )
 where
  validateRotateAfter :: String -> Either String RotationConfig
  validateRotateAfter arg =
    case readMaybe arg of
      Just n -> maybe (Left "--persistence-rotate-after must be positive") Right $ mkRotationConfig n
      Nothing -> Left "--persistence-rotate-after must be a positive number"

hydraNodeCommand :: ParserInfo Command
hydraNodeCommand =
  info
    ( commandParser
        <**> versionInfo
        <**> hydraScriptCatalogue
        <**> helper
    )
    ( fullDesc
        <> progDesc "Starts a Hydra Node"
        <> header "hydra-node - Implementation of the Hydra Head protocol"
    )
 where
  versionInfo :: Parser (a -> a)
  versionInfo =
    infoOption
      (showVersion hydraNodeVersion)
      (long "version" <> help "Show version")

  hydraScriptCatalogue :: Parser (a -> a)
  hydraScriptCatalogue =
    infoOption
      (decodeUtf8 $ encodePretty Contract.hydraScriptCatalogue)
      (long "hydra-script-catalogue" <> help "Dump Hydra script catalogue as JSON")

-- | Default contestation period of 12 hours, aligned with Cardano's safe zone
-- on mainnet. The safe zone is approximately 3 * k / f where k = 2160 (security
-- parameter) and f = 0.05 (active slot coefficient), ensuring finality guarantees.
-- See: https://github.com/cardano-scaling/hydra/issues/2389
defaultContestationPeriod :: ContestationPeriod
defaultContestationPeriod = 43200 -- 12 hours in seconds

-- | Default unsynced period, computed as half of the default contestation period.
defaultUnsyncedPeriod :: UnsyncedPeriod
defaultUnsyncedPeriod = defaultUnsyncedPeriodFor defaultContestationPeriod

contestationPeriodParser :: Parser ContestationPeriod
contestationPeriodParser = fromMaybe defaultContestationPeriod <$> optional providedContestationPeriodParser

providedContestationPeriodParser :: Parser ContestationPeriod
providedContestationPeriodParser =
  option
    (auto >>= fromNominalDiffTime)
    ( long "contestation-period"
        <> metavar "SECONDS"
        <> completer (listCompleter ["3600", "43200", "86400"])
        <> help
          "Contestation period for close transaction in seconds. \
          \ If this value is not in sync with other participants hydra-node will ignore the initial tx.\
          \ WARNING: On mainnet, this value should be at least 12 hours (43200s) to ensure safety\
          \ against long chain forks. Shorter periods may not provide sufficient time for dispute\
          \ resolution. See https://github.com/cardano-scaling/hydra/issues/2389 for details."
    )

defaultDepositPeriod :: DepositPeriod
defaultDepositPeriod = DepositPeriod 3600

depositPeriodParser :: Parser DepositPeriod
depositPeriodParser = fromMaybe defaultDepositPeriod <$> optional providedDepositPeriodParser

providedDepositPeriodParser :: Parser DepositPeriod
providedDepositPeriodParser =
  option
    (auto >>= DepositPeriod.fromNominalDiffTime)
    ( long "deposit-period"
        <> metavar "SECONDS"
        <> completer (listCompleter ["3600", "7200", "43200"])
        <> help
          "Minimum time before deadline to consider deposits. Together with \
          \deposit-activation this sets the deadline on any drafted deposit \
          \transactions to now + deposit-activation + 2 x deposit-period."
    )

defaultDepositActivation :: ActivationDelay
defaultDepositActivation = ActivationDelay.seconds 3600

depositActivationParser :: Parser ActivationDelay
depositActivationParser = fromMaybe defaultDepositActivation <$> optional providedDepositActivationParser

providedDepositActivationParser :: Parser ActivationDelay
providedDepositActivationParser =
  option
    (auto >>= depositActivationFromNominalDiffTime)
    ( long "deposit-activation"
        <> metavar "SECONDS"
        <> completer (listCompleter ["3600", "7200", "43200"])
        <> help
          "Time a deposit must mature before it is considered active and can be \
          \incremented. Controls only the Inactive -> Active transition, \
          \independently of deposit-period."
    )

depositActivationFromNominalDiffTime :: MonadFail m => NominalDiffTime -> m ActivationDelay
depositActivationFromNominalDiffTime = ActivationDelay.fromNominalDiffTime

unsyncedPeriodParser :: Parser UnsyncedPeriod
unsyncedPeriodParser =
  option
    (UnsyncedPeriod <$> auto)
    ( long "unsynced-period"
        <> metavar "SECONDS"
        <> completer (listCompleter ["1800", "3600", "21600"])
        <> help
          "Period of time after which we consider the node becoming unsynced \
          \with the chain. Beyond this period the node will refuse to process \
          \new transactions and signing snapshots. If not provided, defaults to \
          \half of the contestation period."
    )

data InvalidOptions
  = MaximumNumberOfPartiesExceeded
  | CardanoAndHydraKeysMismatch
  | MissingHydraScriptsTxId
  | NetworkMismatch
  | BlockfrostUrlMissing
  | InvalidTLSCredentials
  | DuplicatePeerKeys
  | InvalidConfiguredPeriod String
  deriving stock (Eq, Show)

-- | The error for a Blockfrost backend without a base URL in 'run' options.
blockfrostUrlMissingMessage :: String
blockfrostUrlMissingMessage =
  "The Blockfrost backend needs a base URL: pass --blockfrost-url, or set \
  \base-url under chain.backend in the --config file. For Blockfrost itself \
  \use https://cardano-<network>.blockfrost.io (mainnet, preprod or preview)"

-- The network name used to select published scripts is not preserved after
-- parsing, so recognize those scripts by their transaction ids instead.
publishedScriptsNetworkMismatch :: [TxId] -> ChainBackendOptions -> Bool
publishedScriptsNetworkMismatch hydraScriptsTxId chainBackendOptions =
  case chainBackendOptions of
    Direct DirectOptions{networkId} ->
      any
        ( \(network, expectedNetworkId) ->
            maybe
              False
              (`sameHydraScriptsTxIds` hydraScriptsTxId)
              (publishedTxIds network)
              && networkId /= expectedNetworkId
        )
        publishedScriptsNetworks
    Blockfrost _ -> False
 where
  publishedTxIds network =
    case (parseNetworkTxIds hydraNodeVersion network :: Either String [TxId]) of
      Right txIds -> Just txIds
      Left _ -> Nothing

sameHydraScriptsTxIds :: [TxId] -> [TxId] -> Bool
sameHydraScriptsTxIds txIds otherTxIds =
  Set.fromList txIds == Set.fromList otherTxIds

-- | Pure parsing of `Option` from a list of arguments.
--
-- The Blockfrost backend needs a base URL. @--blockfrost-url@ parses as empty
-- when absent. @publish-scripts@ takes no config file, so @--blockfrost@
-- without @--blockfrost-url@ fails here, with a message that names the fix.
-- For @run@, the URL may come from a config file instead, so
-- operational parsing checks it after the config file and the command line
-- are merged.
parseHydraCommandFromArgs :: [String] -> ParserResult Command
parseHydraCommandFromArgs args =
  case execParserPure defaultPrefs hydraNodeCommand args of
    Success cmd
      | missingBlockfrostUrl cmd ->
          Failure $ parserFailure defaultPrefs hydraNodeCommand (ErrorMsg missingBlockfrostUrlError) []
    parsed -> parsed
 where
  missingBlockfrostUrl :: Command -> Bool
  missingBlockfrostUrl = \case
    Publish PublishOptions{chainBackendOptions = Blockfrost BlockfrostOptions{baseUrl}} -> null baseUrl
    _ -> False

  missingBlockfrostUrlError :: String
  missingBlockfrostUrlError =
    "--blockfrost needs --blockfrost-url. For Blockfrost itself use \
    \https://cardano-<network>.blockfrost.io (mainnet, preprod or preview)"

-- | Parse the given list of arguments, exiting on failure.
parseHydraCommandFromArgsWith :: [String] -> IO Command
parseHydraCommandFromArgsWith = handleParseResult . parseHydraCommandFromArgs

-- | Convert an 'Options' instance into the corresponding list of command-line arguments.
--
-- This is useful in situations where one wants to programmatically define 'Options', providing
-- some measure of type safety, without having to juggle with strings.
toArgs :: RunOptions -> [String]
toArgs
  RunOptions
    { verbosity
    , nodeId
    , listen
    , advertise
    , peers
    , apiHost
    , apiPort
    , tlsCertPath
    , tlsKeyPath
    , monitoringHost
    , monitoringPort
    , hydraSigningKey
    , hydraVerificationKeys
    , persistenceDir
    , persistenceRotateAfter
    , chainConfig
    , ledgerConfig
    , whichEtcd
    , apiTransactionTimeout
    } =
    isVerbose verbosity
      <> ["--node-id", unpack nId]
      <> ["--listen", showHost listen]
      <> maybe [] (\h -> ["--advertise", showHost h]) advertise
      <> ["--api-host", show apiHost]
      <> toArgApiPort apiPort
      <> toWhichEtcd whichEtcd
      <> maybe [] (\cert -> ["--tls-cert", cert]) tlsCertPath
      <> maybe [] (\key -> ["--tls-key", key]) tlsKeyPath
      <> ["--monitoring-host", show monitoringHost]
      <> ["--hydra-signing-key", hydraSigningKey]
      <> concatMap (\vk -> ["--hydra-verification-key", vk]) hydraVerificationKeys
      <> concatMap toArgPeer peers
      <> maybe [] (\port -> ["--monitoring-port", show port]) monitoringPort
      <> ["--persistence-dir", persistenceDir]
      <> maybe [] (\rotateAfter -> ["--persistence-rotate-after", show (rotationInterval rotateAfter)]) persistenceRotateAfter
      <> argsChainConfig chainConfig
      <> argsLedgerConfig
      <> ["--api-transaction-timeout", show apiTransactionTimeout]
   where
    (NodeId nId) = nodeId

    toWhichEtcd = \case
      SystemEtcd -> ["--use-system-etcd"]
      EmbeddedEtcd -> []

    isVerbose = \case
      Quiet -> ["--quiet"]
      _ -> []

    toArgPeer :: Host -> [String]
    toArgPeer p =
      ["--peer", show p]

    toArgStartChainFrom = \case
      Just ChainPointAtGenesis ->
        ["--start-chain-from", "0"]
      Just (ChainPoint (SlotNo slotNo) headerHash) ->
        let headerHashBase16 = toString (serialiseToRawBytesHexText headerHash)
         in ["--start-chain-from", show slotNo <> "." <> headerHashBase16]
      Nothing ->
        []

    argsChainConfig = \case
      Offline
        OfflineChainConfig
          { offlineHeadSeed
          , initialUTxOFile
          , ledgerGenesisFile
          } ->
          ["--offline-head-seed", toString $ serialiseToRawBytesHexText offlineHeadSeed]
            <> ["--initial-utxo", initialUTxOFile]
            <> case ledgerGenesisFile of
              Just fp -> ["--ledger-genesis", fp]
              Nothing -> []
      Cardano
        CardanoChainConfig
          { hydraScriptsTxId
          , cardanoSigningKey
          , cardanoVerificationKeys
          , startChainFrom
          , contestationPeriod
          , depositPeriod
          , depositActivation
          , unsyncedPeriod
          , chainBackendOptions
          } ->
          ( case chainBackendOptions of
              Blockfrost BlockfrostOptions{projectPath, baseUrl} ->
                ["--blockfrost", projectPath, "--blockfrost-url", baseUrl]
              Direct DirectOptions{networkId, nodeSocket} ->
                toArgNetworkId networkId
                  <> toArgNodeSocket nodeSocket
          )
            <> ["--hydra-scripts-tx-id", intercalate "," $ toString . serialiseToRawBytesHexText <$> hydraScriptsTxId]
            <> ["--cardano-signing-key", cardanoSigningKey]
            <> ["--contestation-period", show contestationPeriod]
            <> ["--deposit-period", show depositPeriod]
            <> ["--deposit-activation", show depositActivation]
            <> maybe [] (\period -> ["--unsynced-period", show period]) unsyncedPeriod
            <> concatMap (\vk -> ["--cardano-verification-key", vk]) cardanoVerificationKeys
            <> toArgStartChainFrom startChainFrom

    argsLedgerConfig =
      ["--ledger-protocol-parameters", cardanoLedgerProtocolParametersFile]

    CardanoLedgerConfig
      { cardanoLedgerProtocolParametersFile
      } = ledgerConfig

toArgNodeSocket :: SocketPath -> [String]
toArgNodeSocket nodeSocket = ["--node-socket", unFile nodeSocket]

toArgApiPort :: PortNumber -> [String]
toArgApiPort apiPort = ["--api-port", show apiPort]

toArgNetworkId :: NetworkId -> [String]
toArgNetworkId = \case
  Mainnet -> ["--mainnet"]
  Testnet (NetworkMagic magic) -> ["--testnet-magic", show magic]

-- | Command-line overrides retain presence independently of the supplied value.
-- Lists append in order; key lists are never deduplicated independently.
data RunOptionsOverrides = RunOptionsOverrides
  { overrideQuiet :: Bool
  , overrideNodeId :: Maybe NodeId
  , overrideListen :: Maybe Host
  , overrideAdvertise :: Maybe Host
  , overridePeers :: [Host]
  , overrideApiHost :: Maybe IP
  , overrideApiPort :: Maybe PortNumber
  , overrideTlsCert :: Maybe FilePath
  , overrideTlsKey :: Maybe FilePath
  , overrideMonitoringHost :: Maybe IP
  , overrideMonitoringPort :: Maybe PortNumber
  , overrideSigningKey :: Maybe FilePath
  , overrideVerificationKeys :: [FilePath]
  , overridePersistenceDir :: Maybe FilePath
  , overrideRotation :: Maybe RotationConfig
  , overrideLedger :: Maybe FilePath
  , overrideSystemEtcd :: Bool
  , overrideTimeout :: Maybe ApiTransactionTimeout
  , overrideChain :: ChainOverrides
  }
  deriving stock (Eq, Show)

data ChainOverrides = ChainOverrides
  { overrideSeed :: Maybe HeadSeed
  , overrideInitialUTxO :: Maybe FilePath
  , overrideGenesis :: Maybe FilePath
  , overrideScripts :: Maybe [TxId]
  , overrideCardanoSigningKey :: Maybe FilePath
  , overrideCardanoVerificationKeys :: [FilePath]
  , overrideStart :: Maybe ChainPoint
  , overrideContestation :: Maybe ContestationPeriod
  , overrideDeposit :: Maybe DepositPeriod
  , overrideActivation :: Maybe ActivationDelay
  , overrideUnsynced :: Maybe UnsyncedPeriod
  , overrideNetwork :: Maybe NetworkId
  , overrideSocket :: Maybe SocketPath
  , overrideBlockfrost :: Maybe FilePath
  , overrideBlockfrostUrl :: Maybe String
  }
  deriving stock (Eq, Show)

runOptionsOverridesParser :: Parser RunOptionsOverrides
runOptionsOverridesParser =
  RunOptionsOverrides
    <$> flag False True (long "quiet" <> short 'q')
    <*> optional providedNodeIdParser
    <*> optional providedListenParser
    <*> optional advertiseParser
    <*> many peerParser
    <*> optional providedApiHostParser
    <*> optional providedApiPortParser
    <*> optional tlsCertPathParser
    <*> optional tlsKeyPathParser
    <*> optional providedMonitoringHostParser
    <*> optional monitoringPortParser
    <*> optional providedHydraSigningKeyFileParser
    <*> many hydraVerificationKeyFileParser
    <*> optional providedPersistenceDirParser
    <*> optional persistenceRotateAfterParser
    <*> optional providedCardanoLedgerProtocolParametersParser
    <*> flag False True (long "use-system-etcd")
    <*> optional providedApiTransactionTimeoutParser
    <*> ( ChainOverrides
            <$> optional offlineHeadSeedParser
            <*> optional providedInitialUTxOFileParser
            <*> optional (strOption $ long "ledger-genesis" <> metavar "FILE")
            <*> optional (hydraScriptsTxIdsParser <|> some hydraScriptsTxIdParser <|> hydraScriptsDefaultParser)
            <*> optional providedCardanoSigningKeyFileParser
            <*> many cardanoVerificationKeyFileParser
            <*> optional startChainFromParser
            <*> optional providedContestationPeriodParser
            <*> optional providedDepositPeriodParser
            <*> optional providedDepositActivationParser
            <*> optional unsyncedPeriodParser
            <*> optional (flag' Mainnet (long "mainnet") <|> (Testnet . NetworkMagic <$> option auto (long "testnet-magic")))
            <*> optional providedNodeSocketParser
            <*> optional providedBlockfrostProjectPathParser
            <*> optional providedBlockfrostBaseUrlParser
        )

parseRunOptionsOverrides :: [String] -> ParserResult RunOptionsOverrides
parseRunOptionsOverrides = execParserPure defaultPrefs $ info (runOptionsOverridesParser <**> helper) fullDesc

parseRunOptionsOverridesWith :: [String] -> IO RunOptionsOverrides
parseRunOptionsOverridesWith = handleParseResult . parseRunOptionsOverrides

applyRunOptionsOverrides :: RunOptions -> RunOptionsOverrides -> Either String RunOptions
applyRunOptionsOverrides base patch = do
  chain <- applyChainOverrides base.chainConfig patch.overrideChain
  pure
    base
      { verbosity = if patch.overrideQuiet then Quiet else base.verbosity
      , nodeId = fromMaybe base.nodeId patch.overrideNodeId
      , listen = fromMaybe base.listen patch.overrideListen
      , advertise = patch.overrideAdvertise <|> base.advertise
      , peers = nub $ base.peers <> patch.overridePeers
      , apiHost = fromMaybe base.apiHost patch.overrideApiHost
      , apiPort = fromMaybe base.apiPort patch.overrideApiPort
      , tlsCertPath = patch.overrideTlsCert <|> base.tlsCertPath
      , tlsKeyPath = patch.overrideTlsKey <|> base.tlsKeyPath
      , monitoringHost = fromMaybe base.monitoringHost patch.overrideMonitoringHost
      , monitoringPort = patch.overrideMonitoringPort <|> base.monitoringPort
      , hydraSigningKey = fromMaybe base.hydraSigningKey patch.overrideSigningKey
      , hydraVerificationKeys = base.hydraVerificationKeys <> patch.overrideVerificationKeys
      , persistenceDir = fromMaybe base.persistenceDir patch.overridePersistenceDir
      , persistenceRotateAfter = patch.overrideRotation <|> base.persistenceRotateAfter
      , ledgerConfig = maybe base.ledgerConfig CardanoLedgerConfig patch.overrideLedger
      , whichEtcd = if patch.overrideSystemEtcd then SystemEtcd else base.whichEtcd
      , apiTransactionTimeout = fromMaybe base.apiTransactionTimeout patch.overrideTimeout
      , chainConfig = chain
      }

applyChainOverrides :: ChainConfig -> ChainOverrides -> Either String ChainConfig
applyChainOverrides base patch
  | hasOffline && hasCardano = Left "Offline and Cardano chain flags cannot be combined"
  | otherwise = case (base, patch.overrideSeed) of
      (Offline cfg, Just seed) -> Right $ Offline $ offline seed cfg.initialUTxOFile cfg.ledgerGenesisFile
      (Cardano{}, Just seed) -> Right $ Offline $ offline seed "utxo.json" Nothing
      (Offline cfg, Nothing)
        | hasCardano -> Left "Cardano chain flags cannot override an offline configuration"
        | otherwise -> Right $ Offline $ offline cfg.offlineHeadSeed cfg.initialUTxOFile cfg.ledgerGenesisFile
      (Cardano cfg, Nothing)
        | hasOffline -> Left "Offline chain flags require --offline-head-seed"
        | otherwise -> Cardano <$> cardano cfg
 where
  offline seed initial genesis =
    OfflineChainConfig
      { offlineHeadSeed = seed
      , initialUTxOFile = fromMaybe initial patch.overrideInitialUTxO
      , ledgerGenesisFile = patch.overrideGenesis <|> genesis
      }
  hasOffline = isJust patch.overrideSeed || isJust patch.overrideInitialUTxO || isJust patch.overrideGenesis
  hasCardano =
    or
      [ isJust patch.overrideScripts
      , isJust patch.overrideCardanoSigningKey
      , not $ null patch.overrideCardanoVerificationKeys
      , isJust patch.overrideStart
      , isJust patch.overrideContestation
      , isJust patch.overrideDeposit
      , isJust patch.overrideActivation
      , isJust patch.overrideUnsynced
      , isJust patch.overrideNetwork
      , isJust patch.overrideSocket
      , isJust patch.overrideBlockfrost
      , isJust patch.overrideBlockfrostUrl
      ]
  cardano cfg = do
    let hasDirect = isJust patch.overrideNetwork || isJust patch.overrideSocket
        hasBlockfrost = isJust patch.overrideBlockfrost || isJust patch.overrideBlockfrostUrl
    backend <- case (hasBlockfrost, hasDirect) of
      (True, True) -> Left "Direct and Blockfrost backend flags cannot be combined"
      (True, False) ->
        let original = case cfg.chainBackendOptions of
              Blockfrost blockfrost -> blockfrost
              Direct{} -> defaultBlockfrostOptions
         in Right $
              Blockfrost $
                BlockfrostOptions
                  { projectPath = fromMaybe original.projectPath patch.overrideBlockfrost
                  , baseUrl = fromMaybe original.baseUrl patch.overrideBlockfrostUrl
                  }
      (False, True) ->
        let original = case cfg.chainBackendOptions of
              Direct direct -> direct
              Blockfrost{} -> defaultDirectOptions
         in Right $
              Direct $
                DirectOptions
                  (fromMaybe original.networkId patch.overrideNetwork)
                  (fromMaybe original.nodeSocket patch.overrideSocket)
      (False, False) -> Right cfg.chainBackendOptions
    pure
      cfg
        { hydraScriptsTxId = fromMaybe cfg.hydraScriptsTxId patch.overrideScripts
        , cardanoSigningKey = fromMaybe cfg.cardanoSigningKey patch.overrideCardanoSigningKey
        , cardanoVerificationKeys = cfg.cardanoVerificationKeys <> patch.overrideCardanoVerificationKeys
        , startChainFrom = patch.overrideStart <|> cfg.startChainFrom
        , contestationPeriod = fromMaybe cfg.contestationPeriod patch.overrideContestation
        , depositPeriod = fromMaybe cfg.depositPeriod patch.overrideDeposit
        , depositActivation = fromMaybe cfg.depositActivation patch.overrideActivation
        , unsyncedPeriod = patch.overrideUnsynced <|> cfg.unsyncedPeriod
        , chainBackendOptions = backend
        }
