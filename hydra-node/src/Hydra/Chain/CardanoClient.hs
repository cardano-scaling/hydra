-- | A basic cardano-node client that can talk to a local cardano-node.
--
-- The idea of this module is to provide a Haskell interface on top of
-- cardano-cli's API, using cardano-api types.
module Hydra.Chain.CardanoClient where

import Hydra.Prelude

import Hydra.Cardano.Api hiding (Block, queryCurrentEra)

import Cardano.Api qualified as Api
import Cardano.Api.UTxO qualified as UTxO
import Data.Set qualified as Set
import Text.Printf (printf)

-- XXX: This should be re-exported by cardano-api
-- https://github.com/IntersectMBO/cardano-api/issues/447

data QueryException
  = QueryAcquireException AcquiringFailure
  | QueryEraMismatchException EraMismatch
  | QueryUnsupportedNtcVersionException UnsupportedNtcVersionError
  | QueryProtocolParamsConversionException ProtocolParametersConversionError
  | QueryProtocolParamsEraNotSupported AnyCardanoEra
  | QueryProtocolParamsEncodingFailureOnEra AnyCardanoEra Text
  | QueryEraNotInCardanoModeFailure AnyCardanoEra
  | QueryNotShelleyBasedEraException AnyCardanoEra
  | QueryNotConwayEraOnwardsException AnyCardanoEra
  | QueryRequiresConwayException AnyCardanoEra
  deriving stock (Show, Eq)

instance Exception QueryException where
  displayException = \case
    QueryAcquireException failure -> show failure
    QueryEraMismatchException EraMismatch{ledgerEraName, otherEraName} ->
      -- NOTE: The "ledger" here is the one in the cardano-node and "otherEra" is the one we picked for the query.
      printf "Connected to cardano-node in unsupported era %s, while we requested %s. Please upgrade your hydra-node." ledgerEraName otherEraName
    QueryUnsupportedNtcVersionException err -> show err
    QueryProtocolParamsConversionException err -> show err
    QueryProtocolParamsEraNotSupported unsupportedEraName ->
      printf "Error while querying protocol params using era %s." (show unsupportedEraName :: Text)
    QueryProtocolParamsEncodingFailureOnEra eraName encodingFailure ->
      printf "Error while querying protocol params using era %s: %s." (show eraName :: Text) encodingFailure
    QueryEraNotInCardanoModeFailure eraName ->
      printf "Error while querying using era %s not in cardano mode." (show eraName :: Text)
    QueryNotShelleyBasedEraException eraName ->
      printf "Error while querying using era %s not in shelley based era." (show eraName :: Text)
    QueryNotConwayEraOnwardsException eraName ->
      printf "Error while querying using era %s not in conway based era." (show eraName :: Text)
    QueryRequiresConwayException (AnyCardanoEra era) ->
      printf "This operation requires Conway, but the queried Cardano state is in %s." (show era :: Text)

-- * CardanoClient handle

-- | Handle interface for abstract querying of a cardano node.
data CardanoClient = CardanoClient
  { queryUTxOByAddress :: [Address ShelleyAddr] -> IO UTxO
  , networkId :: NetworkId
  }

-- * Tx Construction / Submission

-- | Submit a (signed) transaction to the node.
--
-- Throws 'SubmitTransactionException' if submission fails.
submitTransaction ::
  LocalNodeConnectInfo ->
  -- | A signed transaction.
  Api.Tx era ->
  IO ()
submitTransaction connectInfo tx@(Api.ShelleyTx era _) =
  submitTxToNodeLocal connectInfo txInMode >>= \case
    TxSubmitSuccess ->
      pure ()
    TxSubmitFail (TxValidationEraMismatch e) ->
      throwIO (SubmitEraMismatch e)
    TxSubmitFail e@TxValidationErrorInCardanoMode{} ->
      throwIO (SubmitTxValidationError e)
    TxSubmitError e ->
      throwIO e
 where
  txInMode =
    TxInMode era tx

-- | Exceptions that 'can' occur during a transaction submission.
--
-- In principle, we can only encounter an 'EraMismatch' at era boundaries, when
-- we try to submit a "next era" transaction as a "current era" transaction, or
-- vice-versa.
-- Similarly, 'TxValidationError' shouldn't occur given that the transaction was
-- safely constructed through 'buildTransaction'.
data SubmitTransactionException
  = SubmitEraMismatch EraMismatch
  | SubmitTxValidationError TxValidationErrorInCardanoMode
  deriving stock (Show)

instance Exception SubmitTransactionException

-- | Await until the given transaction is visible on-chain. Returns the UTxO
-- set produced by that transaction.
--
-- Note that this function loops forever; hence, one probably wants to couple it
-- with a surrounding timeout.
awaitTransaction ::
  LocalNodeConnectInfo ->
  -- | The transaction to watch / await
  Tx ->
  IO UTxO
awaitTransaction connectInfo tx = do
  pollInterval <- realToFrac <$> queryBlockTime connectInfo QueryTip
  go pollInterval
 where
  ins = keys (UTxO.toMap $ utxoFromTx tx)
  go pollInterval = do
    utxo <- queryUTxOByTxIn connectInfo QueryTip ins
    if UTxO.null utxo
      then threadDelay pollInterval >> go pollInterval
      else pure utxo

-- * Local state query

-- | Describes whether to query at the tip or at a specific point.
data QueryPoint = QueryTip | QueryAt ChainPoint
  deriving stock (Eq, Show, Generic)

-- | Query the latest chain point aka "the tip".
queryTip :: LocalNodeConnectInfo -> IO ChainPoint
queryTip connectInfo =
  chainTipToChainPoint <$> getLocalChainTip connectInfo

-- | Query the system start parameter at given point.
--
-- Throws at least 'QueryException' if query fails.
querySystemStart :: LocalNodeConnectInfo -> QueryPoint -> IO SystemStart
querySystemStart connectInfo queryPoint =
  runQuery connectInfo queryPoint QuerySystemStart

-- | Query the era history at given point.
--
-- Throws at least 'QueryException' if query fails.
queryEraHistory :: LocalNodeConnectInfo -> QueryPoint -> IO EraHistory
queryEraHistory connectInfo queryPoint =
  runQuery connectInfo queryPoint QueryEraHistory

-- | Read the L1 era and the result from the same local state acquisition.
queryL1 ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  (forall era. ShelleyBasedEra era -> LocalStateQueryExpr BlockInMode ChainPoint QueryInMode () IO (f era)) ->
  IO (InAnyShelleyBasedEra f)
queryL1 connectInfo queryPoint query =
  runQueryExpr connectInfo queryPoint $ queryL1Expr query

queryL1Expr ::
  (forall era. ShelleyBasedEra era -> LocalStateQueryExpr BlockInMode ChainPoint QueryInMode () IO (f era)) ->
  LocalStateQueryExpr BlockInMode ChainPoint QueryInMode () IO (InAnyShelleyBasedEra f)
queryL1Expr query =
  queryForCurrentEraInConwayEraOnwardsExpr $ \(era :: ConwayEraOnwards era) ->
    let sbe = convert era
     in inAnyShelleyBasedEra sbe <$> query sbe

-- | Keep Conway callers from interpreting another era's data as Conway.
requireConway :: InAnyShelleyBasedEra f -> IO (f ConwayEra)
requireConway = \case
  InAnyShelleyBasedEra ShelleyBasedEraConway result -> pure result
  InAnyShelleyBasedEra era _ -> throwIO $ QueryRequiresConwayException (AnyCardanoEra $ toCardanoEra era)

-- | Query protocol parameters in the era of the requested L1 state.
queryL1ProtocolParameters ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  IO (InAnyShelleyBasedEra LedgerProtocolParameters)
queryL1ProtocolParameters connectInfo queryPoint =
  queryL1 connectInfo queryPoint $ \era ->
    LedgerProtocolParameters <$> queryInShelleyBasedEraExpr era QueryProtocolParameters

-- | Query protocol parameters for a Conway transaction.
queryProtocolParameters ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  IO (PParams LedgerEra)
queryProtocolParameters connectInfo queryPoint =
  unLedgerProtocolParameters <$> (queryL1ProtocolParameters connectInfo queryPoint >>= requireConway)

-- | Query 'GenesisParameters' at a given point.
--
-- Throws at least 'QueryException' if query fails.
queryGenesisParameters ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  IO (GenesisParameters ShelleyEra)
queryGenesisParameters connectInfo queryPoint =
  runQueryExpr connectInfo queryPoint $ do
    queryForCurrentEraInShelleyBasedEraExpr (`queryInShelleyBasedEraExpr` QueryGenesisParameters)

-- | Query the chain's average block time, derived from genesis parameters as
-- 'protocolParamSlotLength' / 'protocolParamActiveSlotsCoefficient'.
--
-- Throws at least 'QueryException' if query fails.
queryBlockTime :: LocalNodeConnectInfo -> QueryPoint -> IO NominalDiffTime
queryBlockTime connectInfo queryPoint = do
  GenesisParameters{protocolParamActiveSlotsCoefficient, protocolParamSlotLength} <-
    Hydra.Chain.CardanoClient.queryGenesisParameters connectInfo queryPoint
  pure $ computeBlockTime protocolParamSlotLength protocolParamActiveSlotsCoefficient

-- | Compute the block time (expected time between blocks) given a slot length
-- and active slot coefficient.
computeBlockTime :: NominalDiffTime -> Rational -> NominalDiffTime
computeBlockTime slotLength activeSlotsCoeff =
  slotLength / realToFrac activeSlotsCoeff

-- | Query unspent outputs in the era of the requested L1 state.
queryL1UTxO ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  QueryUTxOFilter ->
  IO (InAnyShelleyBasedEra UTxO.UTxO)
queryL1UTxO connectInfo queryPoint utxoFilter =
  queryL1 connectInfo queryPoint $ \era ->
    queryInShelleyBasedEraExpr era (QueryUTxO utxoFilter)

-- | The wallet must skip replayed blocks up to the point its balance comes
-- from. Read both from one acquisition, even if the tip moves mid-query.
queryL1WalletUTxO ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  Address ShelleyAddr ->
  IO (ChainPoint, InAnyShelleyBasedEra UTxO.UTxO)
queryL1WalletUTxO connectInfo queryPoint address =
  runQueryExpr connectInfo queryPoint $ do
    point <- queryExpr QueryChainPoint >>= liftIO . throwOnUnsupportedNtcVersion
    let byAddress = QueryUTxOByAddress $ Set.singleton $ AddressShelley address
    outputs <- queryL1Expr $ \era -> queryInShelleyBasedEraExpr era (QueryUTxO byAddress)
    pure (point, outputs)

-- | Query Conway outputs for the given addresses.
queryUTxO :: LocalNodeConnectInfo -> QueryPoint -> [Address ShelleyAddr] -> IO UTxO
queryUTxO connectInfo queryPoint addresses =
  queryL1UTxO connectInfo queryPoint (QueryUTxOByAddress $ Set.fromList $ map AddressShelley addresses)
    >>= requireConway

-- | Query Conway outputs for the given transaction inputs.
queryUTxOByTxIn ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  [TxIn] ->
  IO UTxO
queryUTxOByTxIn connectInfo queryPoint inputs =
  queryL1UTxO connectInfo queryPoint (QueryUTxOByTxIn $ Set.fromList inputs)
    >>= requireConway

queryForCurrentEraInEonExpr ::
  Eon eon =>
  (AnyCardanoEra -> IO a) ->
  (forall era. eon era -> LocalStateQueryExpr b p QueryInMode r IO a) ->
  LocalStateQueryExpr b p QueryInMode r IO a
queryForCurrentEraInEonExpr no yes = do
  k@(AnyCardanoEra era) <- queryCurrentEraExpr
  inEonForEra (liftIO $ no k) yes era

queryForCurrentEraInShelleyBasedEraExpr ::
  (forall era. ShelleyBasedEra era -> LocalStateQueryExpr b p QueryInMode r IO a) ->
  LocalStateQueryExpr b p QueryInMode r IO a
queryForCurrentEraInShelleyBasedEraExpr = queryForCurrentEraInEonExpr (throwIO . QueryNotShelleyBasedEraException)

queryForCurrentEraInConwayEraOnwardsExpr ::
  Eon eon =>
  (forall era. eon era -> LocalStateQueryExpr b p QueryInMode r IO a) ->
  LocalStateQueryExpr b p QueryInMode r IO a
queryForCurrentEraInConwayEraOnwardsExpr = queryForCurrentEraInEonExpr (throwIO . QueryNotConwayEraOnwardsException)

-- | Query UTxO for the address of given verification key at point.
--
-- Throws at least 'QueryException' if query fails.
queryUTxOFor :: LocalNodeConnectInfo -> QueryPoint -> VerificationKey PaymentKey -> IO UTxO
queryUTxOFor connectInfo queryPoint vk =
  case mkVkAddress (localNodeNetworkId connectInfo) vk of
    ShelleyAddressInEra addr ->
      queryUTxO connectInfo queryPoint [addr]
    ByronAddressInEra{} ->
      error "impossible: mkVkAddress returned Byron address."

-- | Query the current set of registered stake pools.
--
-- Throws at least 'QueryException' if query fails.
queryStakePools ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  IO (Set PoolId)
queryStakePools connectInfo queryPoint =
  runQueryExpr connectInfo queryPoint $ do
    queryForCurrentEraInShelleyBasedEraExpr (`queryInShelleyBasedEraExpr` QueryStakePools)

-- * Helpers

-- | Monadic query expression to get current era.
queryCurrentEraExpr :: LocalStateQueryExpr b p QueryInMode r IO AnyCardanoEra
queryCurrentEraExpr =
  queryExpr QueryCurrentEra >>= liftIO . throwOnUnsupportedNtcVersion

-- | Monadic query expression for a 'QueryInShelleyBasedEra'.
queryInShelleyBasedEraExpr ::
  -- | The current running era we can use to query the node
  ShelleyBasedEra era ->
  QueryInShelleyBasedEra era a ->
  LocalStateQueryExpr b p QueryInMode r IO a
queryInShelleyBasedEraExpr sbe query =
  queryExpr (QueryInEra $ QueryInShelleyBasedEra sbe query)
    >>= liftIO
    . throwOnUnsupportedNtcVersion
    >>= liftIO
    . throwOnEraMismatch

-- | Throws at least 'QueryException' if query fails.
runQuery :: LocalNodeConnectInfo -> QueryPoint -> QueryInMode a -> IO a
runQuery connectInfo point query =
  runExceptT (queryNodeLocalState connectInfo queryTarget query) >>= \case
    Left err -> throwIO $ QueryAcquireException err
    Right result -> pure result
 where
  queryTarget =
    case point of
      QueryTip -> VolatileTip
      QueryAt cp -> SpecificPoint cp

-- | Throws at least 'QueryException' if query fails.
runQueryExpr ::
  LocalNodeConnectInfo ->
  QueryPoint ->
  LocalStateQueryExpr BlockInMode ChainPoint QueryInMode () IO a ->
  IO a
runQueryExpr connectInfo point query =
  executeLocalStateQueryExpr connectInfo queryTarget query >>= \case
    Left err -> throwIO $ QueryAcquireException err
    Right result -> pure result
 where
  queryTarget =
    case point of
      QueryTip -> VolatileTip
      QueryAt cp -> SpecificPoint cp

throwOnEraMismatch :: MonadThrow m => Either EraMismatch a -> m a
throwOnEraMismatch res =
  case res of
    Left eraMismatch -> throwIO $ QueryEraMismatchException eraMismatch
    Right result -> pure result

throwOnUnsupportedNtcVersion :: MonadThrow m => Either UnsupportedNtcVersionError a -> m a
throwOnUnsupportedNtcVersion res =
  case res of
    Left unsupportedNtcVersion -> throwIO $ QueryUnsupportedNtcVersionException unsupportedNtcVersion
    Right result -> pure result

localNodeConnectInfo :: NetworkId -> SocketPath -> LocalNodeConnectInfo
localNodeConnectInfo = LocalNodeConnectInfo cardanoModeParams

cardanoModeParams :: ConsensusModeParams
cardanoModeParams = CardanoModeParams $ EpochSlots defaultByronEpochSlots
 where
  -- NOTE(AB): extracted from Parsers in cardano-cli, this is needed to run in 'cardanoMode' which
  -- is the default for cardano-cli
  defaultByronEpochSlots = 21600 :: Word64
