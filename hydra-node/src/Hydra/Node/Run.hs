module Hydra.Node.Run where

import Hydra.Prelude hiding (fromList)

import Cardano.Ledger.BaseTypes (Globals (..), boundRational, mkActiveSlotCoeff, unNonZero)
import Cardano.Ledger.Shelley.API (computeRandomnessStabilisationWindow, computeStabilityWindow)
import Cardano.Slotting.EpochInfo (fixedEpochInfo, hoistEpochInfo)
import Cardano.Slotting.Time (mkSlotLength)
import Control.Monad.Trans.Except (runExcept)
import Control.Tracer (emit)
import Control.Tracer.JSON (Tracer (..), nullTracer, traceWith, withTracer)
import Data.EventSource (EventSink)
import Data.EventSource.Rotation (EventStore (..), RotationConfig (..), newRotatedEventStore)
import Data.EventSource.SQLite (PersistenceException, withSQLiteEventStore)
import Hydra.API.Server (APIServerConfig (..), withAPIServer)
import Hydra.API.ServerOutputFilter (serverOutputFilter)
import Hydra.Cardano.Api (EraHistory (EraHistory), GenesisParameters (..), LedgerEra, PParams, ProtocolParametersConversionError, ShelleyEra, SystemStart (..), Tx, toShelleyNetwork)
import Hydra.Chain (ChainComponent, ChainStateHistory, maximumNumberOfParties)
import Hydra.Chain.Backend (ChainBackend (queryEraHistory, queryGenesisParameters))
import Hydra.Chain.Blockfrost (runBlockfrostBackendWithObserver)
import Hydra.Chain.Cardano (withCardanoChain)
import Hydra.Chain.CardanoClient (QueryPoint (..))
import Hydra.Chain.ChainState (IsChainState (..))
import Hydra.Chain.Direct (runDirectBackend)
import Hydra.Chain.Direct.Handlers (CardanoChainLog (BlockfrostRateLimit))
import Hydra.Chain.Direct.State (initialChainState)
import Hydra.Chain.Offline (loadGenesisFile, withOfflineChain)
import Hydra.Contract.KZGTrustedSetup qualified as KZG
import Hydra.HeadLogic (aggregateNodeState)
import Hydra.HeadLogic.StateEvent (StateEvent (StateEvent, stateChanged), mkCheckpoint)
import Hydra.Ledger (Ledger)
import Hydra.Ledger.Cardano (cardanoLedger, newLedgerEnv)
import Hydra.Logging.Messages (HydraLog (..))
import Hydra.Logging.Monitoring (isMetricSample, withMonitoringForBackend)
import Hydra.Network.Policy (newPolicyAgreement, policyFingerprint)
import Hydra.Node (
  DraftHydraNode (networkOutbox, userValidation),
  HydraNode (eventSinks),
  chainStateHistory,
  connect,
  hydrate,
  initEnvironment,
  runHydraNode,
  wireChainInput,
  wireClientInput,
  wireNetworkInput,
 )
import Hydra.Node.Environment (Environment (..))
import Hydra.Node.Network (NetworkConfiguration (..), withNetwork)
import Hydra.Node.Outbox (Outbox (outboxStalled))
import Hydra.Node.State (NodeState (..), initNodeState)
import Hydra.Options (
  CardanoChainConfig (..),
  ChainBackendOptions (..),
  ChainConfig (..),
  InvalidOptions (..),
  LedgerConfig (..),
  OfflineChainConfig (..),
  RunOptions (..),
  blockfrostUrlMissingMessage,
  validateRunOptions,
 )
import Hydra.UserValidation.IncrementalValidation (cardanoUserValidation)
import Hydra.UserValidationRules (loadUserValidationRules)
import Hydra.Utils (readJsonFileThrow)
import Ouroboros.Consensus.HardFork.History qualified as Consensus
import System.FilePath ((</>))
import Test.QuickCheck (Positive (..))

data ConfigurationException
  = -- XXX: this is not used
    ConfigurationException ProtocolParametersConversionError
  | InvalidOptionException InvalidOptions
  | TrustedSetupException KZG.KZGSetupError
  | PersistenceFormatException PersistenceException
  deriving stock (Show)

instance Exception ConfigurationException where
  displayException = \case
    InvalidOptionException MaximumNumberOfPartiesExceeded ->
      "Maximum number of parties is currently set to: " <> show maximumNumberOfParties
    InvalidOptionException CardanoAndHydraKeysMismatch ->
      "Number of loaded cardano and hydra keys needs to match"
    InvalidOptionException MissingHydraScriptsTxId ->
      "Missing hydra scripts transaction id. Use --hydra-scripts-tx-id or --network."
    InvalidOptionException NetworkMismatch ->
      "Published hydra scripts do not match the configured Cardano network id."
    InvalidOptionException BlockfrostUrlMissing ->
      blockfrostUrlMissingMessage
    ConfigurationException err ->
      "Incorrect protocol parameters configuration provided: " <> show err
    TrustedSetupException err ->
      "Embedded KZG trusted setup could not be loaded: " <> show err
    PersistenceFormatException err ->
      displayException err
        <> " Close and fan out existing Heads using the hydra-node version that created this store before upgrading."
        <> " Keep the original persistence directory for recovery, and use a fresh --persistence-dir for new Heads."

run :: RunOptions -> IO ()
run opts = do
  either (throwIO . InvalidOptionException) pure $ validateRunOptions opts
  withMonitoringForBackend backend monitoringHost monitoringPort nullTracer $ \metricTracer ->
    withTracer verbosity $ \logTracer -> do
      let tracer = Tracer . emit $ \message -> do
            traceWith metricTracer message
            unless (isMetricSample message) $ traceWith logTracer message
      traceWith tracer (NodeOptions opts)
      -- Monitoring is available during warm-up; the client API starts only
      -- after the trusted setup is in memory.
      traceWith tracer LoadingTrustedSetup
      numG1Points <- either (throwIO . TrustedSetupException) pure KZG.warmup
      traceWith tracer TrustedSetupLoaded{numG1Points}
      rules <- traverse loadUserValidationRules policy
      let fingerprint = policyFingerprint <$> rules
      env@Environment{party, otherParties, signingKey} <- initEnvironment opts fingerprint
      -- Ledger
      pparams <- readJsonFileThrow parseJSON (cardanoLedgerProtocolParametersFile ledgerConfig)
      globals <- getGlobalsForChain (contramap DirectChain tracer) chainConfig
      withCardanoLedger pparams globals $ \ledger -> do
        -- Hydrate with event source and sinks
        let stateFile = persistenceDir </> "state"
            dbFile = persistenceDir </> "hydra.db"
        handle (throwIO . PersistenceFormatException) $ withSQLiteEventStore (contramap SQLite tracer) dbFile stateFile $ \store -> do
          eventStore@EventStore{eventSource} <- prepareEventStore store
          -- NOTE: Add any custom sinks here
          let eventSinks :: [EventSink (StateEvent Tx) IO] = []
          draftNode <- hydrate (contramap Node tracer) env ledger initialChainState eventStore eventSinks
          let wetHydraNode = draftNode{userValidation = cardanoUserValidation <$> rules}
          traceWith tracer NodeHydrated
          -- Chain
          withChain <- prepareChainComponent tracer env chainConfig
          withChain (chainStateHistory wetHydraNode) (wireChainInput wetHydraNode) $ \chain -> do
            traceWith tracer ChainBackendStarted
            -- API
            let apiServerConfig = APIServerConfig{host = apiHost, port = apiPort, tlsCertPath, tlsKeyPath, apiTransactionTimeout, listenSocket = Nothing}
            let broadcastStall = fmap fst <$> outboxStalled (networkOutbox wetHydraNode)
            agreement <- newPolicyAgreement party otherParties fingerprint
            withAPIServer apiServerConfig opts env party eventSource (contramap APIServer tracer) initialChainState chain pparams serverOutputFilter broadcastStall (wireClientInput agreement wetHydraNode) $ \(apiSink, server) -> do
              -- Network
              let networkConfiguration =
                    NetworkConfiguration
                      { persistenceDir
                      , signingKey
                      , otherParties
                      , listen
                      , advertise = fromMaybe listen advertise
                      , peers
                      , nodeId
                      , whichEtcd
                      }
              withNetwork
                (contramap Network tracer)
                networkConfiguration
                agreement
                (wireNetworkInput wetHydraNode)
                $ \network -> do
                  traceWith tracer NetworkStarted
                  -- Main loop
                  node <-
                    connect chain network agreement server wetHydraNode
                      <&> addEventSink apiSink
                  traceWith tracer EnteringMainloop
                  runHydraNode node
 where
  backend = case chainConfig of
    Offline{} -> "offline"
    Cardano CardanoChainConfig{chainBackendOptions = Direct{}} -> "direct"
    Cardano CardanoChainConfig{chainBackendOptions = Blockfrost{}} -> "blockfrost"

  addEventSink :: EventSink (StateEvent tx) m -> HydraNode tx m -> HydraNode tx m
  addEventSink sink node = node{eventSinks = sink : eventSinks node}

  withCardanoLedger :: PParams LedgerEra -> Globals -> (Ledger Tx -> m a) -> m a
  withCardanoLedger protocolParams globals action =
    let ledgerEnv = newLedgerEnv protocolParams
     in action (cardanoLedger globals ledgerEnv)

  prepareChainComponent ::
    Monad m =>
    Tracer IO (HydraLog tx) ->
    Environment ->
    ChainConfig ->
    m (ChainStateHistory Tx -> ChainComponent Tx IO a)
  prepareChainComponent tracer Environment{party, otherParties} = \case
    Offline cfg -> pure $ withOfflineChain cfg party otherParties
    Cardano cfg -> pure $ withCardanoChain (contramap DirectChain tracer) cfg party

  prepareEventStore eventStore = do
    case RotateAfter . getPositive <$> persistenceRotateAfter of
      Nothing ->
        pure eventStore
      Just rotationConfig -> do
        let initialState = initNodeState initialChainState
        let aggregator :: IsChainState tx => NodeState tx -> StateEvent tx -> NodeState tx
            aggregator s StateEvent{stateChanged} = aggregateNodeState s stateChanged
        newRotatedEventStore rotationConfig initialState aggregator mkCheckpoint eventStore

  RunOptions
    { verbosity
    , monitoringHost
    , monitoringPort
    , persistenceDir
    , persistenceRotateAfter
    , chainConfig
    , ledgerConfig
    , listen
    , advertise
    , peers
    , nodeId
    , apiHost
    , apiPort
    , tlsCertPath
    , tlsKeyPath
    , whichEtcd
    , apiTransactionTimeout
    , policy
    } = opts

getGlobalsForChain :: Tracer IO CardanoChainLog -> ChainConfig -> IO Globals
getGlobalsForChain tracer = \case
  Offline OfflineChainConfig{ledgerGenesisFile} ->
    -- Offline/devnet: single era, fixedEpochInfo is correct
    loadGenesisFile ledgerGenesisFile
      >>= newGlobals
  Cardano CardanoChainConfig{chainBackendOptions} ->
    -- Online mode: query era history from the chain for correct
    -- slot-to-time conversions in Plutus script evaluation.
    case chainBackendOptions of
      Direct directOptions -> runDirectBackend directOptions globalsFromBackend
      Blockfrost blockfrostOptions -> runBlockfrostBackendWithObserver (traceWith tracer BlockfrostRateLimit) blockfrostOptions globalsFromBackend
 where
  globalsFromBackend :: (ChainBackend m, MonadThrow m) => m Globals
  globalsFromBackend = do
    genesis <- queryGenesisParameters
    eraHistory <- queryEraHistory QueryTip
    newGlobalsWithEraHistory genesis eraHistory

data GlobalsTranslationException = GlobalsTranslationException
  deriving stock (Eq, Show)

instance Exception GlobalsTranslationException

-- | Create new L2 ledger 'Globals' from 'GenesisParameters'.
--
-- Throws at least 'GlobalsTranslationException'
newGlobals :: MonadThrow m => GenesisParameters ShelleyEra -> m Globals
newGlobals genesisParameters = do
  case mkActiveSlotCoeff <$> boundRational protocolParamActiveSlotsCoefficient of
    Nothing -> throwIO GlobalsTranslationException
    Just slotCoeff -> do
      let k = unNonZero protocolParamSecurity
      pure $
        Globals
          { activeSlotCoeff = slotCoeff
          , epochInfo
          , maxKESEvo = fromIntegral protocolParamMaxKESEvolutions
          , maxLovelaceSupply = fromIntegral protocolParamMaxLovelaceSupply
          , networkId = toShelleyNetwork protocolParamNetworkId
          , quorum = fromIntegral protocolParamUpdateQuorum
          , randomnessStabilisationWindow = computeRandomnessStabilisationWindow k slotCoeff
          , securityParameter = protocolParamSecurity
          , slotsPerKESPeriod = fromIntegral protocolParamSlotsPerKESPeriod
          , stabilityWindow = computeStabilityWindow k slotCoeff
          , systemStart = SystemStart protocolParamSystemStart
          }
 where
  GenesisParameters
    { protocolParamSlotsPerKESPeriod
    , protocolParamUpdateQuorum
    , protocolParamMaxLovelaceSupply
    , protocolParamSecurity
    , protocolParamActiveSlotsCoefficient
    , protocolParamSystemStart
    , protocolParamNetworkId
    , protocolParamMaxKESEvolutions
    , protocolParamEpochLength
    , protocolParamSlotLength
    } = genesisParameters
  -- NOTE: uses fixed epoch info for our L2 ledger (only correct for devnet/offline)
  epochInfo = fixedEpochInfo protocolParamEpochLength slotLength
  slotLength = mkSlotLength protocolParamSlotLength

-- | Create new L2 ledger 'Globals' using a proper 'EraHistory' for era-aware
-- slot-to-time conversions. This ensures Plutus scripts receive correct
-- POSIXTime values in their ScriptContext on multi-era chains (mainnet/testnet).
--
-- The last era of the given 'EraHistory' is extended to be unbounded, because
-- the queried era history has a forecast horizon anchored at the tip when the
-- node started. As these 'Globals' are used for the lifetime of the hydra-node,
-- a node running longer than the horizon (3k/f slots, i.e. 36 hours on
-- mainnet) would otherwise reject every Plutus transaction with a validity
-- bound as 'OutsideForecast'. Extending assumes the current era's slot length
-- does not change, matching the linear extrapolation the ledger already
-- applies to time translations via 'unsafeLinearExtendEpochInfo'.
--
-- Throws at least 'GlobalsTranslationException'
newGlobalsWithEraHistory :: MonadThrow m => GenesisParameters ShelleyEra -> EraHistory -> m Globals
newGlobalsWithEraHistory genesisParameters (EraHistory interpreter) = do
  case mkActiveSlotCoeff <$> boundRational protocolParamActiveSlotsCoefficient of
    Nothing -> throwIO GlobalsTranslationException
    Just slotCoeff -> do
      let k = unNonZero protocolParamSecurity
      pure $
        Globals
          { activeSlotCoeff = slotCoeff
          , epochInfo = eraAwareEpochInfo
          , maxKESEvo = fromIntegral protocolParamMaxKESEvolutions
          , maxLovelaceSupply = fromIntegral protocolParamMaxLovelaceSupply
          , networkId = toShelleyNetwork protocolParamNetworkId
          , quorum = fromIntegral protocolParamUpdateQuorum
          , randomnessStabilisationWindow = computeRandomnessStabilisationWindow k slotCoeff
          , securityParameter = protocolParamSecurity
          , slotsPerKESPeriod = fromIntegral protocolParamSlotsPerKESPeriod
          , stabilityWindow = computeStabilityWindow k slotCoeff
          , systemStart = SystemStart protocolParamSystemStart
          }
 where
  GenesisParameters
    { protocolParamSlotsPerKESPeriod
    , protocolParamUpdateQuorum
    , protocolParamMaxLovelaceSupply
    , protocolParamSecurity
    , protocolParamActiveSlotsCoefficient
    , protocolParamSystemStart
    , protocolParamNetworkId
    , protocolParamMaxKESEvolutions
    } = genesisParameters
  eraAwareEpochInfo =
    hoistEpochInfo (first show . runExcept) $
      Consensus.interpreterToEpochInfo (Consensus.unsafeExtendSafeZone interpreter)
