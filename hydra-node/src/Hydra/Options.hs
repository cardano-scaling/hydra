{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Hydra.Options (
  module Hydra.Options,
  ParserResult (..),
  renderFailure,
) where

import Hydra.Prelude

import Control.Arrow (left)
import Control.Lens ((?~))
import Data.Aeson (Value (Object, String), withObject, (.:))
import Data.Aeson.Lens (atKey)

import Control.Tracer.JSON (Verbosity (..))
import Data.ByteString.Char8 qualified as BSC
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
import Test.QuickCheck (Positive (..))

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
-- 'validateRunOptions' rejects it on the effective options, after a config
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
  , persistenceRotateAfter :: Maybe (Positive Natural)
  , chainConfig :: ChainConfig
  , ledgerConfig :: LedgerConfig
  , whichEtcd :: WhichEtcd
  , apiTransactionTimeout :: ApiTransactionTimeout
  , policy :: Maybe FilePath
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- Orphan instances
instance ToJSON a => ToJSON (Positive a) where
  toJSON (Positive a) = toJSON a

instance FromJSON a => FromJSON (Positive a) where
  parseJSON v = Positive <$> parseJSON v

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
    , policy = Nothing
    }
 where
  localhost = IPv4 $ toIPv4 [127, 0, 0, 1]

-- | Merge two 'RunOptions': for each field, @cli@ wins if it differs from
-- 'defaultRunOptions'; otherwise @base@ (e.g. loaded from a config file) wins.
-- Nested chain and ledger configs are merged recursively.
instance Semigroup RunOptions where
  base <> cli =
    RunOptions
      { verbosity = o defaultRunOptions.verbosity base.verbosity cli.verbosity
      , nodeId = o defaultRunOptions.nodeId base.nodeId cli.nodeId
      , listen = o defaultRunOptions.listen base.listen cli.listen
      , advertise = o defaultRunOptions.advertise base.advertise cli.advertise
      , -- Lists are unioned so that YAML entries and CLI flags are both
        -- included.  Duplicates are removed.  There is no way to "clear" the
        -- YAML list from the CLI; if you need full CLI control, simply omit
        -- these fields from the config file.
        peers = nub (base.peers <> cli.peers)
      , apiHost = o defaultRunOptions.apiHost base.apiHost cli.apiHost
      , apiPort = o defaultRunOptions.apiPort base.apiPort cli.apiPort
      , tlsCertPath = o defaultRunOptions.tlsCertPath base.tlsCertPath cli.tlsCertPath
      , tlsKeyPath = o defaultRunOptions.tlsKeyPath base.tlsKeyPath cli.tlsKeyPath
      , monitoringHost = o defaultRunOptions.monitoringHost base.monitoringHost cli.monitoringHost
      , monitoringPort = o defaultRunOptions.monitoringPort base.monitoringPort cli.monitoringPort
      , hydraSigningKey = o defaultRunOptions.hydraSigningKey base.hydraSigningKey cli.hydraSigningKey
      , hydraVerificationKeys = nub (base.hydraVerificationKeys <> cli.hydraVerificationKeys)
      , persistenceDir = o defaultRunOptions.persistenceDir base.persistenceDir cli.persistenceDir
      , persistenceRotateAfter = o defaultRunOptions.persistenceRotateAfter base.persistenceRotateAfter cli.persistenceRotateAfter
      , chainConfig = base.chainConfig <> cli.chainConfig
      , ledgerConfig = base.ledgerConfig <> cli.ledgerConfig
      , whichEtcd = o defaultRunOptions.whichEtcd base.whichEtcd cli.whichEtcd
      , apiTransactionTimeout = o defaultRunOptions.apiTransactionTimeout base.apiTransactionTimeout cli.apiTransactionTimeout
      , policy = o defaultRunOptions.policy base.policy cli.policy
      }
   where
    o :: Eq a => a -> a -> a -> a
    o = overrideField

instance Semigroup ChainConfig where
  Cardano a <> Cardano b = Cardano (a <> b)
  -- If the config file says offline but CLI has the default Cardano config (no
  -- chain flags were supplied), keep the offline config from the file.
  Offline b <> Cardano c
    | c == defaultCardanoChainConfig = Offline b
    | otherwise =
        error
          "Conflicting chain configuration: the config file specifies \
          \offline mode but Cardano-specific flags were also passed on the \
          \command line (e.g. --node-socket, --cardano-signing-key, \
          \--contestation-period, --hydra-scripts-tx-id). \
          \Either remove those CLI flags or change the config file to use \
          \cardano mode."
  -- In all other mixed-mode cases let the CLI value win (e.g. user explicitly
  -- passes --offline-head-seed to override a cardano config file).
  _ <> rhs = rhs

instance Semigroup CardanoChainConfig where
  base <> cli =
    CardanoChainConfig
      { hydraScriptsTxId = o defaultCardanoChainConfig.hydraScriptsTxId base.hydraScriptsTxId cli.hydraScriptsTxId
      , cardanoSigningKey = o defaultCardanoChainConfig.cardanoSigningKey base.cardanoSigningKey cli.cardanoSigningKey
      , -- Lists are unioned so that YAML peer entries and CLI --cardano-verification-key
        -- flags are both included rather than one silently replacing the other.
        -- Duplicates are removed.
        cardanoVerificationKeys = nub (base.cardanoVerificationKeys <> cli.cardanoVerificationKeys)
      , startChainFrom = o defaultCardanoChainConfig.startChainFrom base.startChainFrom cli.startChainFrom
      , contestationPeriod = mergedContestationPeriod
      , depositPeriod = o defaultCardanoChainConfig.depositPeriod base.depositPeriod cli.depositPeriod
      , depositActivation = o defaultCardanoChainConfig.depositActivation base.depositActivation cli.depositActivation
      , unsyncedPeriod = mergedUnsyncedPeriod
      , chainBackendOptions = base.chainBackendOptions <> cli.chainBackendOptions
      }
   where
    o :: Eq a => a -> a -> a -> a
    o = overrideField
    mergedContestationPeriod =
      o defaultCardanoChainConfig.contestationPeriod base.contestationPeriod cli.contestationPeriod
    -- unsyncedPeriod is automatically derived from contestationPeriod when not
    -- set explicitly. We detect "explicitly set" by checking whether the
    -- stored value differs from what would have been auto-derived for that
    -- side's own contestationPeriod. If neither side looks to have set it on
    -- purpose, we re-derive from the merged contestationPeriod so that
    -- overriding contestation from the CLI also shifts the derived
    -- unsynced-period.
    --
    -- Known limitation: if a user explicitly sets unsyncedPeriod to exactly
    -- the auto-derived value (e.g. 30min unsynced with 1h contestation), the
    -- heuristic cannot tell it apart from "unset" and will re-derive if the
    -- merged contestationPeriod differs. Setting a non-default value or
    -- using only one of YAML/CLI avoids this.
    yamlSetUnsynced = base.unsyncedPeriod /= defaultUnsyncedPeriodFor base.contestationPeriod
    cliSetUnsynced = cli.unsyncedPeriod /= defaultUnsyncedPeriodFor cli.contestationPeriod
    mergedUnsyncedPeriod
      | cliSetUnsynced = cli.unsyncedPeriod
      | yamlSetUnsynced = base.unsyncedPeriod
      | otherwise = defaultUnsyncedPeriodFor mergedContestationPeriod

instance Semigroup ChainBackendOptions where
  Direct a <> Direct b = Direct (a <> b)
  Blockfrost a <> Blockfrost b = Blockfrost (a <> b)
  _ <> rhs = rhs

-- | Merge 'RunOptions' from a config file with those parsed from the
-- command-line arguments @args@, the command line taking precedence.
--
-- A command line without chain backend flags parses as the default 'Direct'
-- backend, which '<>' cannot tell apart from explicit flags whose values equal
-- the defaults. So the config file's backend is the command line's fallback:
-- it stands in for the parsed backend unless @args@ contain one of
-- 'chainBackendFlags', as @--flag value@ or @--flag=value@.
mergeRunOptions :: [String] -> RunOptions -> RunOptions -> RunOptions
mergeRunOptions args base cli =
  base <> cliWithBackend
 where
  cliWithBackend =
    case (base.chainConfig, cli.chainConfig) of
      (Cardano baseChain, Cardano cliChain)
        | not (any isBackendFlag args) ->
            cli{chainConfig = Cardano (withBackend baseChain.chainBackendOptions cliChain)}
      _ -> cli

  isBackendFlag arg =
    any (\backendFlag -> arg == backendFlag || (backendFlag <> "=") `isPrefixOf` arg) chainBackendFlags

  -- Built in full because a record update of 'chainBackendOptions' alone is
  -- ambiguous with 'PublishOptions'.
  withBackend :: ChainBackendOptions -> CardanoChainConfig -> CardanoChainConfig
  withBackend backend cfg =
    CardanoChainConfig
      { hydraScriptsTxId = cfg.hydraScriptsTxId
      , cardanoSigningKey = cfg.cardanoSigningKey
      , cardanoVerificationKeys = cfg.cardanoVerificationKeys
      , startChainFrom = cfg.startChainFrom
      , contestationPeriod = cfg.contestationPeriod
      , depositPeriod = cfg.depositPeriod
      , depositActivation = cfg.depositActivation
      , unsyncedPeriod = cfg.unsyncedPeriod
      , chainBackendOptions = backend
      }

-- | The command-line flags that select a chain backend or set one of its
-- options.
chainBackendFlags :: [String]
chainBackendFlags =
  ["--mainnet", "--testnet-magic", "--node-socket", "--blockfrost", "--blockfrost-url"]

instance Semigroup DirectOptions where
  base <> cli =
    DirectOptions
      { networkId = o defaultDirectOptions.networkId base.networkId cli.networkId
      , nodeSocket = o defaultDirectOptions.nodeSocket base.nodeSocket cli.nodeSocket
      }
   where
    o :: Eq a => a -> a -> a -> a
    o = overrideField

instance Semigroup BlockfrostOptions where
  base <> cli =
    BlockfrostOptions
      { projectPath = o defaultBlockfrostOptions.projectPath base.projectPath cli.projectPath
      , baseUrl = o defaultBlockfrostOptions.baseUrl base.baseUrl cli.baseUrl
      }
   where
    o :: Eq a => a -> a -> a -> a
    o = overrideField

instance Semigroup LedgerConfig where
  CardanoLedgerConfig base <> CardanoLedgerConfig cli =
    CardanoLedgerConfig $
      overrideField
        defaultLedgerConfig.cardanoLedgerProtocolParametersFile
        base
        cli

-- | Use @cli@ if it differs from @def@, otherwise keep @base@.
--
-- Note: if the user explicitly passes a CLI flag whose value happens to equal
-- the default (e.g. @--api-port 4001@ when 4001 is the default), the config
-- file value wins. This is a known limitation of inferring intent from equality
-- with the default; a proper fix would require tracking which flags were
-- explicitly set (e.g. via @Maybe@-wrapped parser results).
overrideField :: Eq a => a -> a -> a -> a
overrideField def base cli
  | cli /= def = cli
  | otherwise = base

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
    <*> optional policyFileParser
      -- Consume --config FILE so it appears in --help and is accepted by the
      -- parser.  The value is stripped from argv before this parser runs (see
      -- Main.hs), so this is purely for documentation purposes.
      <* optional configFileParser

policyFileParser :: Parser FilePath
policyFileParser =
  strOption
    ( long "policy"
        <> metavar "FILE"
        <> help "User policy file for extra validation of L2 transactions and deposits."
    )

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
cardanoLedgerProtocolParametersParser =
  strOption
    ( long "ledger-protocol-parameters"
        <> metavar "FILE"
        <> value "protocol-parameters.json"
        <> showDefault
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
  , depositActivation :: DepositPeriod
  -- ^ Time a deposit must mature before it is considered active. Controls only
  -- the Inactive -> Active transition, independently of 'depositPeriod'.
  , unsyncedPeriod :: UnsyncedPeriod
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
    , unsyncedPeriod = defaultUnsyncedPeriod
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
initialUTxOFileParser =
  option
    str
    ( long "initial-utxo"
        <> metavar "FILE"
        <> value "utxo.json"
        <> showDefault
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
      , unsyncedPeriod = fromMaybe (defaultUnsyncedPeriodFor contestationPeriod) maybeUnsyncedPeriod
      , chainBackendOptions
      }

blockfrostProjectPathParser :: Parser FilePath
blockfrostProjectPathParser =
  strOption
    ( long "blockfrost"
        <> metavar "FILE"
        <> showDefault
        <> value defaultBlockfrostOptions.projectPath
        <> help
          "Blockfrost project path containing the api key."
    )

blockfrostBaseUrlParser :: Parser String
blockfrostBaseUrlParser =
  option
    (eitherReader nonEmptyUrl)
    ( long "blockfrost-url"
        <> metavar "URL"
        <> value defaultBlockfrostOptions.baseUrl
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
nodeSocketParser =
  strOption
    ( long "node-socket"
        <> metavar "FILE"
        <> value defaultDirectOptions.nodeSocket
        <> showDefault
        <> help
          "Filepath to local unix domain socket used to communicate with \
          \the cardano node."
    )

cardanoSigningKeyFileParser :: Parser FilePath
cardanoSigningKeyFileParser =
  strOption
    ( long "cardano-signing-key"
        <> metavar "FILE"
        <> showDefault
        <> value defaultCardanoChainConfig.cardanoSigningKey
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
hydraSigningKeyFileParser =
  option
    str
    ( long "hydra-signing-key"
        <> metavar "FILE"
        <> value "hydra.sk"
        <> showDefault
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
nodeIdParser =
  option
    str
    ( long "node-id"
        <> short 'n'
        <> metavar "NODE-ID"
        <> value "hydra-node-1"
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
listenParser =
  option
    auto
    ( long "listen"
        <> short 'l'
        <> value (Host "0.0.0.0" 5001)
        <> showDefault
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
apiHostParser =
  option
    auto
    ( long "api-host"
        <> value "127.0.0.1"
        <> metavar "IP"
        <> showDefault
        <> help "Listen address for incoming client API connections."
    )

apiPortParser :: Parser PortNumber
apiPortParser =
  option
    (maybeReader readPort)
    ( long "api-port"
        <> value 4001
        <> showDefault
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
monitoringHostParser =
  option
    auto
    ( long "monitoring-host"
        <> value "127.0.0.1"
        <> metavar "IP"
        <> showDefault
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
apiTransactionTimeoutParser =
  option
    (ApiTransactionTimeout <$> auto)
    ( long "api-transaction-timeout"
        <> metavar "SECONDS"
        <> value defaultApiTransactionTimeout
        <> showDefault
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
persistenceDirParser =
  option
    str
    ( long "persistence-dir"
        <> metavar "DIR"
        <> value "./"
        <> help
          "The directory where the Hydra Head state is stored.\
          \Do not edit these files manually!"
    )

persistenceRotateAfterParser :: Parser (Positive Natural)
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
  validateRotateAfter :: String -> Either String (Positive Natural)
  validateRotateAfter arg =
    case readMaybe arg of
      Just n | n > 0 -> Right (Positive n)
      _ -> Left "--persistence-rotate-after must be a positive number"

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
contestationPeriodParser =
  option
    (auto >>= fromNominalDiffTime)
    ( long "contestation-period"
        <> metavar "SECONDS"
        <> value defaultContestationPeriod
        <> showDefault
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
depositPeriodParser =
  option
    (auto >>= DepositPeriod.fromNominalDiffTime)
    ( long "deposit-period"
        <> metavar "SECONDS"
        <> value defaultDepositPeriod
        <> showDefault
        <> completer (listCompleter ["3600", "7200", "43200"])
        <> help
          "Minimum time before deadline to consider deposits. Together with \
          \deposit-activation this sets the deadline on any drafted deposit \
          \transactions to now + deposit-activation + 2 x deposit-period."
    )

defaultDepositActivation :: DepositPeriod
defaultDepositActivation = DepositPeriod 3600

depositActivationParser :: Parser DepositPeriod
depositActivationParser =
  option
    (auto >>= depositActivationFromNominalDiffTime)
    ( long "deposit-activation"
        <> metavar "SECONDS"
        <> value defaultDepositActivation
        <> showDefault
        <> completer (listCompleter ["3600", "7200", "43200"])
        <> help
          "Time a deposit must mature before it is considered active and can be \
          \incremented. Controls only the Inactive -> Active transition, \
          \independently of deposit-period."
    )

-- | Unlike 'DepositPeriod.fromNominalDiffTime', any precision is accepted: the
-- activation is only compared against the chain time and never recorded in a
-- datum on its own, so only a negative one is rejected.
depositActivationFromNominalDiffTime :: MonadFail m => NominalDiffTime -> m DepositPeriod
depositActivationFromNominalDiffTime dt
  | dt < 0 = fail $ "deposit-activation must be >= 0, but is " <> show dt
  | otherwise = pure $ DepositPeriod dt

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
  deriving stock (Eq, Show)

-- | The error for a Blockfrost backend without a base URL in 'run' options.
blockfrostUrlMissingMessage :: String
blockfrostUrlMissingMessage =
  "The Blockfrost backend needs a base URL: pass --blockfrost-url, or set \
  \base-url under chain.backend in the --config file. For Blockfrost itself \
  \use https://cardano-<network>.blockfrost.io (mainnet, preprod or preview)"

-- | Validate cmd line arguments for hydra-node and check if they make sense before actually running the node.
-- Rules we apply:
--  - Check that a Blockfrost backend has a base URL
--      (which may come from the command line or from a config file, so this
--      runs on the options after the two are merged)
--  - Check if number of parties is bigger than our hardcoded limit
--      (by looking at loaded hydra or cardano keys and comparing it to the 'maximumNumberOfParties')
--  - Check that number of loaded hydra keys match with the number of loaded cardano keys
--      (by comparing lengths of the two lists)
validateRunOptions :: RunOptions -> Either InvalidOptions ()
validateRunOptions RunOptions{hydraVerificationKeys, chainConfig} =
  case chainConfig of
    Offline{} -> Right ()
    Cardano CardanoChainConfig{hydraScriptsTxId, cardanoVerificationKeys, chainBackendOptions}
      | Blockfrost BlockfrostOptions{baseUrl} <- chainBackendOptions
      , null baseUrl ->
          Left BlockfrostUrlMissing
      | max (length hydraVerificationKeys) (length cardanoVerificationKeys) + 1 > maximumNumberOfParties ->
          Left MaximumNumberOfPartiesExceeded
      | null hydraScriptsTxId ->
          Left MissingHydraScriptsTxId
      | length cardanoVerificationKeys /= length hydraVerificationKeys ->
          Left CardanoAndHydraKeysMismatch
      | publishedScriptsNetworkMismatch hydraScriptsTxId chainBackendOptions ->
          Left NetworkMismatch
      | otherwise -> Right ()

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
-- 'validateRunOptions' checks it after the config file and the command line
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
    , policy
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
      <> maybe [] (\rotateAfter -> ["--persistence-rotate-after", showPositive rotateAfter]) persistenceRotateAfter
      <> argsChainConfig chainConfig
      <> argsLedgerConfig
      <> ["--api-transaction-timeout", show apiTransactionTimeout]
      <> maybe [] (\file -> ["--policy", file]) policy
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
        error "ChainPointAtGenesis"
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
            <> ["--unsynced-period", show unsyncedPeriod]
            <> concatMap (\vk -> ["--cardano-verification-key", vk]) cardanoVerificationKeys
            <> toArgStartChainFrom startChainFrom

    argsLedgerConfig =
      ["--ledger-protocol-parameters", cardanoLedgerProtocolParametersFile]

    CardanoLedgerConfig
      { cardanoLedgerProtocolParametersFile
      } = ledgerConfig

    showPositive :: Show a => Positive a -> String
    showPositive (Positive x) = show x

toArgNodeSocket :: SocketPath -> [String]
toArgNodeSocket nodeSocket = ["--node-socket", unFile nodeSocket]

toArgApiPort :: PortNumber -> [String]
toArgApiPort apiPort = ["--api-port", show apiPort]

toArgNetworkId :: NetworkId -> [String]
toArgNetworkId = \case
  Mainnet -> ["--mainnet"]
  Testnet (NetworkMagic magic) -> ["--testnet-magic", show magic]
