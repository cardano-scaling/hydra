module Bench.Options where

import Bench.Counts hiding (clusterSize)
import Hydra.Prelude

import Bench.Lifecycle (LifecycleSettings (..))
import Data.Text (splitOn)
import Hydra.Cardano.Api (NetworkId, SocketPath)
import Hydra.Chain (maximumNumberOfParties)
import Hydra.Network (Host, readHost)
import Hydra.Options (networkIdParser, nodeSocketParser)
import Options.Applicative (
  Parser,
  ParserInfo,
  auto,
  command,
  flag,
  fullDesc,
  header,
  help,
  helper,
  hsubparser,
  info,
  long,
  maybeReader,
  metavar,
  option,
  progDesc,
  short,
  str,
  strOption,
  value,
 )
import Options.Applicative.Builder (argument)

data UTxOSize = Constant | Growing | Mixed | Plateau PositiveCount deriving stock (Eq, Show, Read)

data Options
  = StandaloneOptions
      { datasetFiles :: [FilePath]
      , outputDirectory :: Maybe FilePath
      , timeoutSeconds :: NominalDiffTime
      , startingNodeId :: Int
      , incrementalOps :: Bool
      , waitForTxValid :: Bool
      , cborClients :: Bool
      }
  | DatasetOptions
      { outputDirectory :: Maybe FilePath
      , timeoutSeconds :: NominalDiffTime
      , datasetUTxO :: UTxOSize
      , numberOfTxs :: TransactionCount
      , clusterSize :: ClusterSize
      , startingNodeId :: Int
      , incrementalOps :: Bool
      , waitForTxValid :: Bool
      , cborClients :: Bool
      , generationSeed :: Maybe Int
      }
  | DemoOptions
      { outputDirectory :: Maybe FilePath
      , numberOfTxs :: TransactionCount
      , timeoutSeconds :: NominalDiffTime
      , networkId :: NetworkId
      , nodeSocket :: SocketPath
      , hydraClients :: NonEmpty Host
      , pumbaCommand :: Maybe String
      , cborClients :: Bool
      }
  | LifecycleOptions
      { outputDirectory :: Maybe FilePath
      , lifecycleTxs :: LifecycleCount
      , timeoutSeconds :: NominalDiffTime
      , startingNodeId :: Int
      , generationSeed :: Maybe Int
      , lifecycleSettings :: LifecycleSettings
      }
  | MatrixOptions
      { outputDirectory :: Maybe FilePath
      , timeoutSeconds :: NominalDiffTime
      , numberOfTxs :: TransactionCount
      , startingNodeId :: Int
      , clusterSizes :: NonEmpty ClusterSize
      , utxoShapes :: [UTxOSize]
      , incrementalModes :: [Bool]
      , waitForTxValidModes :: [Bool]
      , cborClients :: Bool
      , generationSeed :: Maybe Int
      -- ^ Cell i derives its dataset from seed + i: distinct but reproducible.
      }
  | GenerateOptions
      { datasetUTxO :: UTxOSize
      , numberOfTxs :: TransactionCount
      , clusterSize :: ClusterSize
      , datasetTitle :: Maybe Text
      , generationSeed :: Maybe Int
      , outputFile :: FilePath
      }

benchOptionsParser :: ParserInfo Options
benchOptionsParser =
  info
    ( hsubparser
        ( command "single" standaloneOptionsInfo
            <> command "datasets" datasetOptionsInfo
            <> command "generate" generateOptionsInfo
            <> command "demo" demoOptionsInfo
            <> command "lifecycle" lifecycleOptionsInfo
            <> command "matrix" matrixOptionsInfo
        )
        <**> helper
    )
    ( fullDesc
        <> progDesc
          "Starts a cluster of Hydra nodes interconnected through a network and \
          \talking to a local cardano devnet, possibly generates an initial UTxO set and a bunch \
          \of valid transactions, and send those transactions to the cluster as \
          \fast as possible.\n \
          \Arguments control various parameters of the run, like number of nodes, \
          \number of transactions generated, or the 'scenarios' to run. See individual \
          \help for each command for more usage info.\n \
          \Environment: HYDRA_NODE_RTS_FLAGS appends '+RTS <flags> -RTS' to every \
          \spawned hydra-node (e.g. \"-N2 -T\"); CI probes this help text for the \
          \variable name before enabling it, so keep this mention intact."
        <> header "bench - load tester for Hydra node cluster"
    )

standaloneOptionsInfo :: ParserInfo Options
standaloneOptionsInfo =
  info
    standaloneOptionsParser
    (progDesc "Runs a scenario reusing a previous dataset/s from some directory.")

standaloneOptionsParser :: Parser Options
standaloneOptionsParser =
  StandaloneOptions
    <$> many filepathParser
    <*> optional outputDirectoryParser
    <*> timeoutParser
    <*> startingNodeIdParser
    <*> incrementalOpsParser
    <*> waitForTxValidParser
    <*> cborClientsParser

outputDirectoryParser :: Parser FilePath
outputDirectoryParser =
  strOption
    ( long "output-directory"
        <> metavar "DIR"
        <> help
          "The directory where to output markdown-formatted benchmark results. \
          \ If not set, raw text summary will be printed to the console. (default: none)"
    )

numberOfTxsParser :: Parser TransactionCount
numberOfTxsParser =
  option
    auto
    ( long "number-of-txs"
        <> value defaultTransactionCount
        <> metavar "INT"
        <> help "Number of txs to generate (default: 100)"
    )

timeoutParser :: Parser NominalDiffTime
timeoutParser =
  option
    auto
    ( long "timeout"
        <> value 600.0
        <> metavar "SECONDS"
        <> help
          "The timeout for the run, in seconds (default: '600s')"
    )

clusterSizeParser :: Parser ClusterSize
clusterSizeParser =
  option
    auto
    ( long "cluster-size"
        <> value defaultClusterSize
        <> metavar "INT"
        <> help
          "The number of Hydra nodes to start and connect (default: 3)"
    )

startingNodeIdParser :: Parser Int
startingNodeIdParser =
  option
    auto
    ( long "starting-node-id"
        <> short 'i'
        <> value 0
        <> metavar "INT"
        <> help
          "The starting point for ids allocated to nodes in the cluster. This \
          \ id controls TCP ports allocation for various servers run by the nodes, \
          \ it's useful to change if local processes on the machine running the \
          \ benchmark conflicts with default ports allocation scheme (default: 0)"
    )

utxoSizeParser :: Parser UTxOSize
utxoSizeParser =
  option
    auto
    ( long "utxo-size"
        <> value Constant
        <> metavar "UTxOSize"
        <> help
          "Generated UTxO shape. 'Constant' keeps the head UTxO at a fixed size by \
          \ submitting self-transfers. 'Growing' adds one extra output per tx so the \
          \ head UTxO grows over the run. 'Mixed' grows for the first half of the run \
          \ then contracts via 2-in 1-out merges for the second half. 'Plateau N' \
          \ (quoted, e.g. --utxo-size 'Plateau 1000') splits each client's funds \
          \ into N outputs and then holds that size with full-value self-transfers, \
          \ so every snapshot carries a large UTxO set."
    )

demoOptionsInfo :: ParserInfo Options
demoOptionsInfo =
  info
    demoOptionsParser
    ( progDesc
        "Run bench scenario over local demo. \
        \ This requires having in the background: \
        \   * cardano node running on specified node-socket. \
        \   * hydra nodes listening on specified hosts."
    )

demoOptionsParser :: Parser Options
demoOptionsParser =
  DemoOptions
    <$> optional outputDirectoryParser
    <*> numberOfTxsParser
    <*> timeoutParser
    <*> networkIdParser
    <*> nodeSocketParser
    <*> ((:|) <$> hydraClientsParser <*> many hydraClientsParser)
    <*> optional pumbaCommandParser
    <*> cborClientsParser

pumbaCommandParser :: Parser String
pumbaCommandParser =
  strOption
    ( long "pumba-command"
        <> metavar "CMD"
        <> help
          "Shell command to run as a network fault injector (e.g. pumba) once the \
          \Head is open and deposits are finalized. The process is started just before \
          \transaction submission begins and is terminated before the Head is closed."
    )

hydraClientsParser :: Parser Host
hydraClientsParser =
  option (maybeReader readHost) $
    long "hydra-client"
      <> help
        ( "A hydra node api address to connect to. This is using the form <host>:<port>, \
          \where <host> can be an IP address, or a host name. Can be \
          \provided multiple times, once for each participant (current maximum limit is "
            <> show maximumNumberOfParties
            <> " )."
        )

datasetOptionsInfo :: ParserInfo Options
datasetOptionsInfo =
  info
    datasetOptionsParser
    ( progDesc
        "Run scenarios from one or several dataset files, concatenating the \
        \ output to single document. This is useful to produce a summary \
        \ page describing alternative runs."
    )

datasetOptionsParser :: Parser Options
datasetOptionsParser =
  DatasetOptions
    <$> optional outputDirectoryParser
    <*> timeoutParser
    <*> utxoSizeParser
    <*> numberOfTxsParser
    <*> clusterSizeParser
    <*> startingNodeIdParser
    <*> incrementalOpsParser
    <*> waitForTxValidParser
    <*> cborClientsParser
    <*> optional generationSeedParser

generateOptionsInfo :: ParserInfo Options
generateOptionsInfo =
  info
    generateOptionsParser
    ( progDesc
        "Generate a dataset file without running it. The bench-e2e-diff CI \
        \ workflow uses this to produce one workload that both sides of an \
        \ A/B comparison then run via 'single'."
    )

generateOptionsParser :: Parser Options
generateOptionsParser =
  GenerateOptions
    <$> utxoSizeParser
    <*> numberOfTxsParser
    <*> clusterSizeParser
    <*> optional datasetTitleParser
    <*> optional generationSeedParser
    <*> outputFileParser

datasetTitleParser :: Parser Text
datasetTitleParser =
  strOption
    ( long "title"
        <> metavar "TEXT"
        <> help
          "Title embedded in the dataset. Reports and the CI diff comment \
          \ identify scenarios by it, so keep it unique per scenario and put \
          \ the workload parameters in it. Defaults to the generator's title."
    )

generationSeedParser :: Parser Int
generationSeedParser =
  option
    auto
    ( long "seed"
        <> metavar "INT"
        <> help "Fix the generation seed for reproducible datasets. Random when unset."
    )

outputFileParser :: Parser FilePath
outputFileParser =
  strOption
    ( long "out"
        <> metavar "FILE"
        <> help "Where to write the generated dataset JSON."
    )

incrementalOpsParser :: Parser Bool
incrementalOpsParser =
  flag
    False
    True
    ( long "incremental-ops"
        <> help
          "If set, the bench will also exercise one incremental commit and \
          \ one incremental decommit per client during the main transaction \
          \ submission window, and report their finalisation times. Off by \
          \ default."
    )

cborClientsParser :: Parser Bool
cborClientsParser =
  flag
    False
    True
    ( long "cbor"
        <> help
          "If set, the bench clients connect to the hydra-nodes using the \
          \ binary CBOR API encoding (encoding=cbor) instead of JSON. Useful \
          \ to compare the client API encodings. Off by default."
    )

waitForTxValidParser :: Parser Bool
waitForTxValidParser =
  flag
    False
    True
    ( long "wait-for-tx-valid"
        <> help
          "If set, the submitter waits for each tx's confirmation before \
          \ posting the next one (one in-flight tx per client). If unset, \
          \ txs are fired as fast as the queue drains so the head's \
          \ saturation throughput is exercised. Off by default."
    )

filepathParser :: Parser FilePath
filepathParser =
  argument
    str
    ( metavar "FILE"
        <> help "Path to a JSON-formatted dataset descriptor file."
    )

matrixOptionsInfo :: ParserInfo Options
matrixOptionsInfo =
  info
    matrixOptionsParser
    ( progDesc
        "Run a scenario matrix over cluster sizes, UTxO shapes, and \
        \ incremental-ops modes. Writes a single 'scenarios.md' to the output \
        \ directory with a leading comparison table plus one section per cell."
    )

matrixOptionsParser :: Parser Options
matrixOptionsParser =
  MatrixOptions
    <$> optional outputDirectoryParser
    <*> timeoutParser
    <*> numberOfTxsParser
    <*> startingNodeIdParser
    <*> clusterSizesParser
    <*> utxoShapesParser
    <*> incrementalModesParser
    <*> waitForTxValidModesParser
    <*> cborClientsParser
    <*> optional generationSeedParser

clusterSizesParser :: Parser (NonEmpty ClusterSize)
clusterSizesParser =
  option
    (maybeReader (parseListOf >=> nonEmpty))
    ( long "cluster-sizes"
        <> value defaultClusterSizes
        <> metavar "LIST"
        <> help "Comma-separated cluster sizes to iterate (default: 1,2,3)"
    )

utxoShapesParser :: Parser [UTxOSize]
utxoShapesParser =
  option
    (maybeReader parseListOf)
    ( long "shapes"
        <> value [Constant, Growing, Mixed]
        <> metavar "LIST"
        <> help "Comma-separated UTxO shapes to iterate. 'Constant' uses self-transfers so the head UTxO stays flat; 'Growing' adds outputs over time; 'Mixed' grows then contracts. (default: Constant,Growing,Mixed)"
    )

incrementalModesParser :: Parser [Bool]
incrementalModesParser =
  option
    (maybeReader parseListOf)
    ( long "incremental-modes"
        <> value [False, True]
        <> metavar "LIST"
        <> help "Comma-separated incremental-ops modes, e.g. False,True (default: False,True)"
    )

waitForTxValidModesParser :: Parser [Bool]
waitForTxValidModesParser =
  option
    (maybeReader parseListOf)
    ( long "wait-modes"
        <> value [False, True]
        <> metavar "LIST"
        <> help
          "Comma-separated wait-for-tx-valid modes. True keeps one in-flight \
          \ tx per client (round-trip-bound throughput); False fires all txs \
          \ as fast as possible (saturation throughput). Default: False,True"
    )

parseListOf :: Read a => String -> Maybe [a]
parseListOf s = traverse (readMaybe . toString) (splitOn "," (toText s))

-- | The lifecycle scenario shares dataset generation and startup with benchmarks.
lifecycleOptionsInfo :: ParserInfo Options
lifecycleOptionsInfo = info parser (progDesc "Run a local Head lifecycle with a disappearing peer and a recording timeline.")
 where
  parser =
    LifecycleOptions
      <$> optional outputDirectoryParser
      <*> option auto (long "number-of-txs" <> value defaultLifecycleCount <> metavar "INT" <> help "Number of transactions; at least three (default: 100).")
      <*> timeoutParser
      <*> startingNodeIdParser
      <*> optional generationSeedParser
      <*> ( LifecycleSettings
              <$> option auto (long "phase-seconds" <> value 10 <> metavar "SECONDS" <> help "Hold healthy phase boundaries for recording (zero is allowed).")
              <*> option auto (long "peer-pause-seconds" <> value defaultPeerPause <> metavar "SECONDS" <> help "How long to suspend a participant; must be positive.")
              <*> option auto (long "tx-interval-ms" <> value 250 <> metavar "MILLISECONDS" <> help "Delay between confirmed baseline transactions.")
              <*> flag False True (long "metrics-showcase" <> help "Also exercise input pressure, invalid transactions, etcd quorum loss, incremental funds and selective fanout on the local devnet.")
          )
