{-# LANGUAGE RecordWildCards #-}

module Hydra.Chain.Blockfrost.Client (
  module Hydra.Chain.Blockfrost.Client,
  module Blockfrost.Client,
) where

import Hydra.Prelude

import Blockfrost.Client (
  Block (..),
  BlockHash (..),
  Genesis (..),
  Project,
  Slot (..),
  TransactionCBOR (..),
  TxHash (..),
  TxHashCBOR (..),
  allPages,
  def,
  getBlock,
  getBlockTxsCBOR',
  getLedgerGenesis,
  listPools,
  projectFromFile,
  tryError,
  unBlockHash,
  unSlot,
 )
import Blockfrost.Client qualified as Blockfrost
import Blockfrost.Client.Types qualified as BF
import Cardano.Chain.Genesis (mainnetProtocolMagicId)
import Cardano.Crypto.ProtocolMagic (ProtocolMagicId (..))
import Data.Map.Strict qualified as Map
import Data.Time.Clock.POSIX
import Hydra.Cardano.Api hiding (LedgerState, fromNetworkMagic, queryGenesisParameters, txId)

import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api.PParams
import Cardano.Ledger.BaseTypes (EpochInterval (..), NonNegativeInterval, UnitInterval, boundRational, nonZero)
import Cardano.Ledger.Binary.Version (mkVersion)
import Cardano.Ledger.Coin (CompactForm (CompactCoin))
import Cardano.Ledger.Compactible (fromCompact, toCompact)
import Cardano.Ledger.Conway.Core (
  DRepVotingThresholds (..),
  PoolVotingThresholds (..),
  ppCommitteeMaxTermLengthL,
  ppCommitteeMinSizeL,
  ppDRepActivityL,
  ppDRepDepositL,
  ppDRepVotingThresholdsL,
  ppGovActionDepositL,
  ppGovActionLifetimeL,
  ppPoolVotingThresholdsL,
 )
import Cardano.Ledger.Conway.PParams (ppMinFeeRefScriptCostPerByteL)
import Cardano.Ledger.Plutus (ExUnits (..), Language (..), Prices (..))
import Cardano.Ledger.Plutus.CostModels (CostModel, CostModels, mkCostModel, mkCostModels)
import Cardano.Ledger.Shelley.API (ProtVer (..))
import Cardano.Slotting.Time (RelativeTime (..), mkSlotLength)
import Conduit (MonadUnliftIO (..))
import Control.Lens ((.~), (^.))
import Control.Retry (RetryAction (..), RetryPolicyM, capDelay, fullJitterBackoff, limitRetries, limitRetriesByCumulativeDelay, natTransformRetryPolicy, retrying, retryingDynamic)
import Data.Aeson.Types qualified as Aeson
import Data.SOP.NonEmpty (nonEmptyFromList)
import Data.Set qualified as Set
import Data.Text qualified as T
import Hydra.Cardano.Api.Value qualified as ApiValue
import Hydra.Tx (ScriptRegistry, newScriptRegistry, txId)
import Money qualified
import Ouroboros.Consensus.Block (GenesisWindow (..))
import Ouroboros.Consensus.HardFork.History (Bound (..), EraEnd (..), EraParams (..), EraSummary (..), SafeZone (..), Summary (..), initBound, pattern NoPerasEnabled)
import Servant.API (Capture, Get, Header', JSON, Required, Strict, (:>))
import Servant.Client (ClientEnv, client, runClientM)
import System.IO.Error (userError)

data BlockfrostException
  = TimeoutOnUTxO TxId
  | NoUTxOFound (Address ShelleyAddr)
  | FailedToDecodeAddress Text
  | ByronAddressNotSupported
  | FailedUTxOForHash Text
  | FailedEraHistory
  | DeserialiseError Text
  deriving stock (Show)

data APIBlockfrostError
  = BlockfrostError Text
  | BlockfrostClientError BlockfrostException
  | DecodeError Text
  | IncompleteBlock BlockHash Integer Int
  | MissingBlockNo BlockHash
  | MissingBlockSlot (Maybe Slot)
  | BlockfrostRateLimited
  | MissingNextBlockHash BlockHash
  | NotEnoughBlockConfirmations BlockHash
  deriving stock (Show)
  deriving anyclass (Exception)

isRetryable :: APIBlockfrostError -> Bool
isRetryable = \case
  BlockfrostError _ -> True
  BlockfrostClientError _ -> False
  -- Deterministic: the same CBOR fails the same way on every retry, and both
  -- poll loops retry without limit, so this must crash rather than spin.
  DecodeError _ -> False
  IncompleteBlock{} -> True
  MissingBlockNo _ -> True
  MissingBlockSlot _ -> True
  BlockfrostRateLimited -> True
  -- next block not yet available/confirmed: poll again
  MissingNextBlockHash _ -> True
  NotEnoughBlockConfirmations _ -> True

-- * Retry logic

-- | Maximum number of retries for transient Blockfrost errors.
maxRetries :: Int
maxRetries = 10

-- | Retry policy for transient Blockfrost errors: full-jitter exponential
-- backoff with 1s base, capped at 60s, at most 'maxRetries' retries.
blockfrostRetryPolicy :: MonadIO m => RetryPolicyM m
blockfrostRetryPolicy = capDelay 60_000_000 (fullJitterBackoff 1_000_000) <> limitRetries maxRetries

-- | Rate-limit retry policy for transaction submission: like
-- 'blockfrostRetryPolicy', but gives up well before the upper validity bound
-- of close/contest transactions (@now + min(contestationPeriod, maxGraceTime
-- = 200s)@, set at construction and not refreshed on retry). Retrying past
-- that point could only surface an expired-validity error instead of a timely
-- rate-limit failure the caller can react to. The cumulative delay limit only
-- kicks in once reached, so the worst case is ~120s plus one more (up to 60s)
-- delay, still below 'maxGraceTime'. The limit applies to each request on its
-- own (see 'BlockfrostClientEnv'), and a submission is a single request.
submissionRetryPolicy :: MonadIO m => RetryPolicyM m
submissionRetryPolicy = limitRetriesByCumulativeDelay 120_000_000 blockfrostRetryPolicy

-- | Policy for awaiting eventually-consistent query results (tx inclusion,
-- indexer catch-up): full-jitter backoff capped at 10s per attempt, giving up
-- once retries have accumulated ~5 minutes of waiting. Not to be confused
-- with 'blockfrostRetryPolicy', which handles HTTP 429 inside every request.
awaitPolicy :: MonadIO m => RetryPolicyM m
awaitPolicy =
  limitRetriesByCumulativeDelay (300 * 1_000_000) $
    capDelay 10_000_000 (fullJitterBackoff 1_000_000)

-- | Load the Blockfrost project: requests go to the base URL, and the whole
-- stripped content of the file, of any length, is the project id. A
-- blockfrost.io project file, the network name followed by the project id,
-- is sent as it is.
projectFromFileWithBaseUrl :: String -> FilePath -> IO Blockfrost.Project
projectFromFileWithBaseUrl url path = do
  projectId <- T.strip . decodeUtf8 <$> readFileBS path
  when (T.null projectId) $
    throwIO . userError $
      "Blockfrost project file " <> path <> " is empty"
  pure $ Blockfrost.Project (Blockfrost.CustomURL url) projectId

-- | Like 'runBlockfrostM' but with a custom rate-limit retry policy.
runBlockfrostMWith ::
  MonadUnliftIO m =>
  RetryPolicyM m ->
  Blockfrost.Project ->
  BlockfrostClientT IO a ->
  m a
runBlockfrostMWith = runBlockfrostMWithObserver (pure ())

-- | Like 'runBlockfrostMWith', and count each HTTP 429 response, including
-- the last response when a request's retries are exhausted. The callback runs
-- inside the request and does not change the retry policy.
runBlockfrostMWithObserver ::
  MonadUnliftIO m =>
  m () ->
  RetryPolicyM m ->
  Blockfrost.Project ->
  BlockfrostClientT IO a ->
  m a
runBlockfrostMWithObserver onRateLimit policy prj action =
  withRunInIO $ \runInIO -> do
    bfEnv <- newBlockfrostClientEnv (runInIO onRateLimit) (natTransformRetryPolicy runInIO policy) prj
    runBlockfrostWith bfEnv action >>= \case
      Right val -> pure val
      Left Blockfrost.BlockfrostUsageLimitReached -> throwIO BlockfrostRateLimited
      Left err -> throwIO $ BlockfrostError (show err)

-- | Run a Blockfrost client action, retrying each request that is rate limited
-- (HTTP 429) using 'blockfrostRetryPolicy'. The policy applies to each request
-- on its own: a request that succeeded is not sent again when a later one is
-- rate limited, and the action, including any 'tryError' in it, sees the 429
-- only once that request's retries are exhausted. Neither the API nor
-- blockfrost-client gives a Retry-After delay, so the delay is blind. Gives up
-- by throwing 'BlockfrostRateLimited'.
runBlockfrostM :: MonadIO m => Blockfrost.Project -> BlockfrostClientT IO a -> m a
runBlockfrostM prj = liftIO . runBlockfrostMWith blockfrostRetryPolicy prj

-- * Client monad

-- | Client monad for the Blockfrost API, used in place of blockfrost-client's
-- own 'Blockfrost.BlockfrostClientT'. The request functions of
-- blockfrost-client run in either. They differ only in how a failed request is
-- retried, see 'requestRetryAction' and 'BlockfrostClientEnv'.
newtype BlockfrostClientT m a = BlockfrostClientT (ExceptT Blockfrost.BlockfrostError (ReaderT BlockfrostClientEnv m) a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadError Blockfrost.BlockfrostError)

-- | What a 'BlockfrostClientT' action needs to send requests for one project:
-- the HTTP client, the blockfrost-client configuration from which its request
-- functions read the project, the callback run on each HTTP 429 response, and
-- the policy under which a request answered with HTTP 429 is sent again. That
-- policy applies to each request on its own, so its limits bound the retries
-- of one request, not of the action. The retry settings in the
-- blockfrost-client configuration are not used.
data BlockfrostClientEnv = BlockfrostClientEnv ClientEnv Blockfrost.ClientConfig (IO ()) (RetryPolicyM IO)

-- | Prepare to send requests for the given project, with the callback run on
-- each HTTP 429 response and the policy to retry it under. blockfrost-client
-- builds a 'Blockfrost.ClientConfig' only inside its own runner, so one is
-- taken from there.
newBlockfrostClientEnv :: IO () -> RetryPolicyM IO -> Blockfrost.Project -> IO BlockfrostClientEnv
newBlockfrostClientEnv onRateLimit rateLimitPolicy prj =
  BlockfrostClientEnv
    <$> Blockfrost.newEnvByProject prj
    <*> (Blockfrost.runBlockfrost prj Blockfrost.getConf >>= either (throwIO . BlockfrostError . show) pure)
    <*> pure onRateLimit
    <*> pure rateLimitPolicy

instance MonadIO m => Blockfrost.MonadBlockfrost (BlockfrostClientT m) where
  liftBlockfrostClient bfRequest =
    BlockfrostClientT . ExceptT . ReaderT $ \(BlockfrostClientEnv httpEnv _ onRateLimit rateLimitPolicy) ->
      liftIO $
        retrying
          rateLimitPolicy
          (\_ result -> pure $ isRateLimited result)
          ( \_ -> do
              result <-
                first Blockfrost.fromServantClientError
                  <$> retryingDynamic
                    Blockfrost.defaultRetryPolicy
                    (\_ -> pure . either (requestRetryAction . Blockfrost.fromServantClientError) (const DontRetry))
                    (\_ -> runClientM bfRequest httpEnv)
              when (isRateLimited result) onRateLimit
              pure result
          )
   where
    isRateLimited :: Either Blockfrost.BlockfrostError b -> Bool
    isRateLimited = \case
      Left Blockfrost.BlockfrostUsageLimitReached -> True
      _ -> False
  getConf =
    BlockfrostClientT . ExceptT . ReaderT $ \(BlockfrostClientEnv _ bfConfig _ _) -> pure (Right bfConfig)

-- | How a failed request is retried within 'BlockfrostClientT' before the
-- rate-limit policy of 'BlockfrostClientEnv' sees it: as in blockfrost-client
-- ('Blockfrost.retriableError' under 'Blockfrost.defaultRetryPolicy'), except
-- that HTTP 429 is returned at once as
-- 'Blockfrost.BlockfrostUsageLimitReached', for the same request to be sent
-- again under the caller's policy.
--
-- blockfrost-client waits a fixed five minutes before each of up to five
-- retries of a 429 and has no setting to change that. Blockfrost answers 429
-- when its rate limit of 10 requests per second (bursts of 500, refilled at 10
-- per second) is exceeded, which clears within seconds, and documents no
-- Retry-After or rate-limit header with it. Its daily quota is answered with
-- 402, which is not retried within a request.
requestRetryAction :: Blockfrost.BlockfrostError -> RetryAction
requestRetryAction = \case
  Blockfrost.BlockfrostUsageLimitReached -> DontRetry
  err -> Blockfrost.retriableError err

-- | Run a 'BlockfrostClientT' action, returning the error of the request that
-- failed it.
runBlockfrostWith :: BlockfrostClientEnv -> BlockfrostClientT IO a -> IO (Either Blockfrost.BlockfrostError a)
runBlockfrostWith bfEnv (BlockfrostClientT action) = runReaderT (runExceptT action) bfEnv

-- | Run a 'BlockfrostClientT' action for the given project, like
-- blockfrost-client's 'Blockfrost.runBlockfrost', retrying each request that
-- is rate limited (HTTP 429) using 'blockfrostRetryPolicy'.
runBlockfrost :: Blockfrost.Project -> BlockfrostClientT IO a -> IO (Either Blockfrost.BlockfrostError a)
runBlockfrost prj action = newBlockfrostClientEnv (pure ()) blockfrostRetryPolicy prj >>= (`runBlockfrostWith` action)

-- | The pinned Blockfrost client cannot decode Plutus V4 cost models.
-- Chain sync only needs the protocol version for the requested epoch.
type EpochParametersAPI =
  "api"
    :> "v0"
    :> Header' '[Required, Strict] "project_id" Text
    :> "epochs"
    :> Capture "number" Integer
    :> "parameters"
    :> Get '[JSON] Aeson.Value

queryEpochProtocolMajor :: MonadIO m => Blockfrost.Epoch -> BlockfrostClientT m Integer
queryEpochProtocolMajor epoch = BF.go $ \prj -> do
  params <-
    Blockfrost.liftBlockfrostClient $
      client (Proxy @EpochParametersAPI) (Blockfrost.projectId prj) (Blockfrost.unEpoch epoch)
  (actual, major) <- either (providerFailure . toText) pure $ Aeson.parseEither parseVersion params
  unless (actual == Blockfrost.unEpoch epoch) $
    providerFailure "Blockfrost returned parameters for a different epoch"
  pure major
 where
  parseVersion = Aeson.withObject "epoch parameters" $ \o ->
    (,) <$> o Aeson..: "epoch" <*> o Aeson..: "protocol_major_ver"

-- | Query for 'TxIn's in the search for outputs containing all the reference
-- scripts of the 'ScriptRegistry'.
--
-- This is implemented by repeated querying until we have all necessary
-- reference scripts as we do only know the transaction id, not the indices.
--
-- Can throw at least 'NewScriptRegistryException' on failure.
queryScriptRegistry ::
  NetworkId ->
  [TxId] ->
  BlockfrostClientT IO ScriptRegistry
queryScriptRegistry networkId txIds = do
  utxo <- queryUTxOByTxIn networkId candidates
  case newScriptRegistry utxo of
    Left e -> liftIO $ throwIO e
    Right sr -> pure sr
 where
  candidates = map (\txid -> TxIn txid (TxIx 0)) txIds

queryProtocolParameters :: MonadIO m => BlockfrostClientT m (PParams LedgerEra)
queryProtocolParameters = do
  pparams <- Blockfrost.getLatestEpochProtocolParams
  minVersion <- nonNegativeProviderInteger "protocol minor version" $ pparams ^. Blockfrost.protocolMinorVer
  maxVersion <- liftIO $ mkVersion $ pparams ^. Blockfrost.protocolMajorVer
  let results = do
        a0 <- boundRational (pparams ^. Blockfrost.a0)
        rho <- boundRational (pparams ^. Blockfrost.rho)
        tau <- boundRational (pparams ^. Blockfrost.tau)
        priceMemory <- boundRational @NonNegativeInterval (pparams ^. Blockfrost.priceMem)
        priceSteps <- boundRational @NonNegativeInterval (pparams ^. Blockfrost.priceStep)
        pvtMotionNoConfidence <- boundRational @UnitInterval =<< pparams ^. Blockfrost.pvtMotionNoConfidence
        pvtCommitteeNormal <- boundRational @UnitInterval =<< pparams ^. Blockfrost.pvtCommitteeNormal
        pvtCommitteeNoConfidence <- boundRational @UnitInterval =<< pparams ^. Blockfrost.pvtCommitteeNoConfidence
        pvtHardForkInitiation <- boundRational @UnitInterval =<< pparams ^. Blockfrost.pvtHardForkInitiation
        pvtPPSecurityGroup <- boundRational @UnitInterval =<< pparams ^. Blockfrost.pvtppSecurityGroup
        dvtMotionNoConfidence <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtMotionNoConfidence
        dvtCommitteeNormal <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtCommitteeNormal
        dvtCommitteeNoConfidence <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtCommitteeNoConfidence
        dvtUpdateToConstitution <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtUpdateToConstitution
        dvtHardForkInitiation <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtHardForkInitiation
        dvtPPNetworkGroup <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtPPNetworkGroup
        dvtPPEconomicGroup <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtPPEconomicGroup
        dvtPPTechnicalGroup <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtPPTechnicalGroup
        dvtPPGovGroup <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtPPGovGroup
        dvtTreasuryWithdrawal <- boundRational @UnitInterval =<< pparams ^. Blockfrost.dvtTreasuryWithdrawal
        committeeMinSize <- pparams ^. Blockfrost.committeeMinSize
        committeeMaxTermLength <- pparams ^. Blockfrost.committeeMaxTermLength
        govActionLifetime <- pparams ^. Blockfrost.govActionLifetime
        govActionDeposit <- fromIntegral <$> pparams ^. Blockfrost.govActionDeposit
        drepDeposit <- fromIntegral <$> pparams ^. Blockfrost.drepDeposit
        drepActivity <- pparams ^. Blockfrost.drepActivity
        minFeeRefScriptCostPerByte <- boundRational @NonNegativeInterval =<< (pparams ^. Blockfrost.minFeeRefScriptCostPerByte)
        pure BlockfrostConversion{..}

  case results of
    Nothing -> liftIO $ throwIO $ DecodeError "Could not decode some values appropriately."
    Just BlockfrostConversion{..} -> do
      feePerByte <- CoinPerByte . CompactCoin <$> nonNegativeProviderInteger "min_fee_a" (pparams ^. Blockfrost.minFeeA)
      fixedFee <- Coin <$> nonNegativeProviderInteger "min_fee_b" (pparams ^. Blockfrost.minFeeB)
      coinsPerByte <- CoinPerByte . CompactCoin <$> nonNegativeProviderInteger "coins_per_utxo_size" (toInteger $ pparams ^. Blockfrost.coinsPerUtxoSize)
      costModels <- toCardanoCostModels (pparams ^. Blockfrost.costModelsRaw)
      parsedMaxBlockSize <- nonNegativeProviderInteger "maxBlockSize" (pparams ^. Blockfrost.maxBlockSize)
      parsedMaxTxSize <- nonNegativeProviderInteger "maxTxSize" (pparams ^. Blockfrost.maxTxSize)
      parsedMaxBlockHeaderSize <- nonNegativeProviderInteger "maxBlockHeaderSize" (pparams ^. Blockfrost.maxBlockHeaderSize)
      parsedKeyDeposit <- Coin <$> nonNegativeProviderInteger "keyDeposit" (toInteger $ pparams ^. Blockfrost.keyDeposit)
      parsedPoolDeposit <- Coin <$> nonNegativeProviderInteger "poolDeposit" (toInteger $ pparams ^. Blockfrost.poolDeposit)
      parsedEMax <- nonNegativeProviderInteger "eMax" (pparams ^. Blockfrost.eMax)
      parsedNOpt <- nonNegativeProviderInteger "nOpt" (pparams ^. Blockfrost.nOpt)
      parsedMinPoolCost <- Coin <$> nonNegativeProviderInteger "minPoolCost" (toInteger $ pparams ^. Blockfrost.minPoolCost)
      parsedCollateralPercent <- nonNegativeProviderInteger "collateralPercent" (pparams ^. Blockfrost.collateralPercent)
      parsedMaxCollateralInputs <- nonNegativeProviderInteger "maxCollateralInputs" (pparams ^. Blockfrost.maxCollateralInputs)
      parsedMaxTxExMem <- nonNegativeProviderInteger "maxTxExMem" (Blockfrost.unQuantity $ pparams ^. Blockfrost.maxTxExMem)
      parsedMaxTxExSteps <- nonNegativeProviderInteger "maxTxExSteps" (Blockfrost.unQuantity $ pparams ^. Blockfrost.maxTxExSteps)
      parsedMaxBlockExMem <- nonNegativeProviderInteger "maxBlockExMem" (Blockfrost.unQuantity $ pparams ^. Blockfrost.maxBlockExMem)
      parsedMaxBlockExSteps <- nonNegativeProviderInteger "maxBlockExSteps" (Blockfrost.unQuantity $ pparams ^. Blockfrost.maxBlockExSteps)
      parsedMaxValSize <- nonNegativeProviderInteger "maxValSize" (Blockfrost.unQuantity $ pparams ^. Blockfrost.maxValSize)
      parsedCommitteeMinSize <- nonNegativeProviderInteger "committeeMinSize" (Blockfrost.unQuantity committeeMinSize)
      parsedCommitteeMaxTermLength <- nonNegativeProviderInteger "committeeMaxTermLength" (Blockfrost.unQuantity committeeMaxTermLength)
      parsedGovActionLifetime <- nonNegativeProviderInteger "govActionLifetime" (Blockfrost.unQuantity govActionLifetime)
      parsedDrepActivity <- nonNegativeProviderInteger "drepActivity" (Blockfrost.unQuantity drepActivity)
      parsedDrepDeposit <- Coin <$> nonNegativeProviderInteger "drep_deposit" drepDeposit
      parsedGovActionDeposit <- Coin <$> nonNegativeProviderInteger "gov_action_deposit" govActionDeposit
      pure $
        emptyPParams
          & ppTxFeePerByteL .~ feePerByte
          & ppTxFeeFixedL .~ fixedFee
          & ppMaxBBSizeL .~ parsedMaxBlockSize
          & ppMaxTxSizeL .~ parsedMaxTxSize
          & ppMaxBHSizeL .~ parsedMaxBlockHeaderSize
          & ppKeyDepositL .~ parsedKeyDeposit
          & ppPoolDepositL .~ parsedPoolDeposit
          & ppEMaxL .~ EpochInterval parsedEMax
          & ppNOptL .~ parsedNOpt
          & ppA0L .~ a0
          & ppRhoL .~ rho
          & ppTauL .~ tau
          & ppProtocolVersionL .~ ProtVer maxVersion minVersion
          & ppMinPoolCostL .~ parsedMinPoolCost
          & ppCoinsPerUTxOByteL .~ coinsPerByte
          & ppCostModelsL .~ costModels
          & ppPricesL .~ Prices priceMemory priceSteps
          & ppMaxTxExUnitsL .~ ExUnits parsedMaxTxExMem parsedMaxTxExSteps
          & ppMaxBlockExUnitsL .~ ExUnits parsedMaxBlockExMem parsedMaxBlockExSteps
          & ppMaxValSizeL .~ parsedMaxValSize
          & ppCollateralPercentageL .~ parsedCollateralPercent
          & ppMaxCollateralInputsL .~ parsedMaxCollateralInputs
          & ppPoolVotingThresholdsL .~ PoolVotingThresholds{pvtMotionNoConfidence, pvtCommitteeNormal, pvtCommitteeNoConfidence, pvtHardForkInitiation, pvtPPSecurityGroup}
          & ppDRepVotingThresholdsL .~ DRepVotingThresholds{dvtMotionNoConfidence, dvtCommitteeNormal, dvtCommitteeNoConfidence, dvtUpdateToConstitution, dvtHardForkInitiation, dvtPPNetworkGroup, dvtPPEconomicGroup, dvtPPTechnicalGroup, dvtPPGovGroup, dvtTreasuryWithdrawal}
          & ppCommitteeMinSizeL .~ parsedCommitteeMinSize
          & ppCommitteeMaxTermLengthL .~ EpochInterval parsedCommitteeMaxTermLength
          & ppGovActionLifetimeL .~ EpochInterval parsedGovActionLifetime
          & ppGovActionDepositL .~ parsedGovActionDeposit
          & ppDRepDepositL .~ parsedDrepDeposit
          & ppDRepActivityL .~ EpochInterval parsedDrepActivity
          & ppMinFeeRefScriptCostPerByteL .~ minFeeRefScriptCostPerByte

toCardanoCostModels :: MonadIO m => Blockfrost.CostModelsRaw -> m Cardano.Ledger.Plutus.CostModels.CostModels
toCardanoCostModels = fmap (mkCostModels . Map.fromList) . traverse convertModel . Map.toList . Blockfrost.unCostModelsRaw
 where
  convertModel :: (MonadIO m, Integral a) => (Blockfrost.ScriptType, [a]) -> m (Language, Cardano.Ledger.Plutus.CostModels.CostModel)
  convertModel (scriptType, values) = do
    language <- maybe (providerFailure "unsupported cost-model language") pure (scriptTypeToPlutusVersion scriptType)
    parameters <- traverse (boundedProviderInteger "cost-model parameter" . toInteger) values
    model <- either (providerFailure . show) pure (mkCostModel language parameters)
    pure (language, model)
-- ** Helpers

toCardanoUTxO :: NetworkId -> TxIn -> Blockfrost.Address -> Maybe Blockfrost.ScriptHash -> Maybe Blockfrost.DatumHash -> [Blockfrost.Amount] -> Maybe Blockfrost.InlineDatum -> BlockfrostClientT IO UTxO
toCardanoUTxO networkId txIn address scriptHash datumHash amount inlineDatum = do
  let addrTxt = Blockfrost.unAddress address
  let datumHash' = Blockfrost.unDatumHash <$> datumHash
  let inlineDatum' = Blockfrost._scriptDatumCborCbor . Blockfrost.unInlineDatum <$> inlineDatum
  val <- toCardanoValue amount
  plutusScript <- maybe (pure Nothing) (queryScript . Blockfrost.unScriptHash) scriptHash
  o <- toCardanoTxOut networkId addrTxt val datumHash' inlineDatum' plutusScript
  pure $ UTxO.singleton txIn o

scriptTypeToPlutusVersion :: Blockfrost.ScriptType -> Maybe Language
scriptTypeToPlutusVersion = \case
  Blockfrost.PlutusV1 -> Just PlutusV1
  Blockfrost.PlutusV2 -> Just PlutusV2
  Blockfrost.PlutusV3 -> Just PlutusV3
  Blockfrost.Timelock -> Nothing

-- | Decode at the provider boundary, before constructing ledger values.
parseProviderHex :: (MonadIO m, SerialiseAsRawBytes a) => Text -> m a
parseProviderHex text =
  case deserialiseFromRawBytesHex (encodeUtf8 text) of
    Left err -> liftIO $ throwIO $ BlockfrostClientError $ DeserialiseError (show err)
    Right value -> pure value

boundedProviderInteger :: forall a m. (Integral a, Bounded a, MonadIO m) => Text -> Integer -> m a
boundedProviderInteger field value
  | value >= toInteger (minBound @a) && value <= toInteger (maxBound @a) = pure $ fromInteger value
  | otherwise = liftIO $ throwIO $ BlockfrostClientError $ DeserialiseError $ field <> " is out of range: " <> show value

-- | Non-negative integral fields include both bounded words and Naturals.
-- Compare after conversion to reject wraparound, before a value reaches ledger code.
nonNegativeProviderInteger :: (Integral a, MonadIO m) => Text -> Integer -> m a
nonNegativeProviderInteger field value
  | value < 0 = providerFailure $ field <> " must be non-negative: " <> show value
  | toInteger result /= value = providerFailure $ field <> " is out of range: " <> show value
  | otherwise = pure result
 where
  result = fromInteger value

providerFailure :: MonadIO m => Text -> m a
providerFailure = liftIO . throwIO . BlockfrostClientError . DeserialiseError

toCardanoPoolId :: MonadIO m => Blockfrost.PoolId -> m (Hash StakePoolKey)
toCardanoPoolId (Blockfrost.PoolId pool) =
  case deserialiseFromBech32 pool of
    Right poolId -> pure poolId
    Left _ -> parseProviderHex pool

toCardanoTxIn :: MonadIO m => Text -> Integer -> m TxIn
toCardanoTxIn hash index = do
  txid <- parseProviderHex hash
  outputIndex <- boundedProviderInteger @Word16 "output index" index
  pure $ TxIn txid (TxIx $ fromIntegral outputIndex)

toCardanoTxOut :: NetworkId -> Text -> Value -> Maybe Text -> Maybe Text -> Maybe PlutusScript -> BlockfrostClientT IO (TxOut ctx)
toCardanoTxOut networkId addrTxt val mDatumHash mInlineDatum plutusScript = do
  datum <-
    case mInlineDatum of
      Nothing ->
        case mDatumHash of
          Nothing -> pure TxOutDatumNone
          Just datumHash -> TxOutDatumHash <$> parseProviderHex datumHash
      Just cborDatum ->
        -- NOTE: The Blockfrost API returns inline datums as base16 encoded CBOR.
        case decodeBase16 cborDatum :: Either String ByteString of
          Left err ->
            liftIO $ throwIO $ BlockfrostClientError $ DeserialiseError $ "Failed to decode inline datum " <> cborDatum <> ": " <> toText err
          Right rawCborDatum ->
            case deserialiseFromCBOR (proxyToAsType (Proxy @HashableScriptData)) rawCborDatum of
              Left err ->
                liftIO $ throwIO $ BlockfrostClientError $ DeserialiseError $ "Failed to deserialise inline datum " <> cborDatum <> ": " <> show err
              Right hashableScriptData -> pure $ TxOutDatumInline hashableScriptData
  case plutusScript of
    Nothing -> do
      case toCardanoAddress addrTxt of
        Nothing -> liftIO $ throwIO $ BlockfrostClientError $ FailedToDecodeAddress addrTxt
        Just addr -> pure $ TxOut addr val datum ReferenceScriptNone
    Just script -> pure $ TxOut (scriptAddr script) val datum (mkScriptRef script)
 where
  scriptAddr script =
    makeShelleyAddressInEra
      shelleyBasedEra
      networkId
      (PaymentCredentialByScript $ hashScript $ PlutusScript script)
      NoStakeAddress

toCardanoPolicyIdAndAssetName :: Text -> BlockfrostClientT IO (PolicyId, AssetName)
toCardanoPolicyIdAndAssetName unit = do
  Blockfrost.AssetDetails{_assetDetailsPolicyId, _assetDetailsAssetName} <- Blockfrost.getAssetDetails (Blockfrost.mkAssetId unit)
  case deserialiseFromRawBytesHex (encodeUtf8 $ Blockfrost.unPolicyId _assetDetailsPolicyId) of
    Left err -> liftIO $ throwIO $ BlockfrostClientError $ DeserialiseError (show err)
    Right policyId -> do
      assetName <- toCardanoAssetName _assetDetailsAssetName
      pure (policyId, assetName)

-- | Blockfrost represents a valid empty asset name as null in asset details.
toCardanoAssetName :: MonadIO m => Maybe Text -> m AssetName
toCardanoAssetName assetName =
  case deserialiseFromRawBytesHex (encodeUtf8 $ fromMaybe "" assetName) of
    Left err -> liftIO $ throwIO $ BlockfrostClientError $ DeserialiseError (show err)
    Right asset -> pure asset

toCardanoValue :: [Blockfrost.Amount] -> BlockfrostClientT IO Value
toCardanoValue amounts = do
  value <- foldMapM convertAmount amounts
  case toCompact (ApiValue.toLedgerValue value) of
    Nothing -> providerFailure "Output value cannot be represented by the ledger"
    Just compact -> pure $ ApiValue.fromLedgerValue (fromCompact compact)
 where
  convertAmount :: Blockfrost.Amount -> BlockfrostClientT IO Value
  convertAmount (Blockfrost.AdaAmount lovelaces) = do
    quantity <- boundedProviderInteger @Word64 "lovelace quantity" (toInteger lovelaces)
    pure $
      fromList
        [
          ( AdaAssetId
          , Quantity (toInteger quantity)
          )
        ]
  convertAmount (Blockfrost.AssetAmount money) = do
    quantity <- boundedProviderInteger @Word64 "asset quantity" (Money.someDiscreteAmount money)
    let currency = Money.someDiscreteCurrency money
    (cardanoPolicyId, assetName) <- toCardanoPolicyIdAndAssetName currency
    pure $
      fromList
        [
          ( AssetId
              cardanoPolicyId
              assetName
          , Quantity (toInteger quantity)
          )
        ]

toCardanoAddress :: Text -> Maybe AddressInEra
toCardanoAddress addrTxt =
  ShelleyAddressInEra <$> deserialiseAddress (AsAddress AsShelleyAddr) addrTxt

toCardanoNetworkId :: MonadIO m => Integer -> m NetworkId
toCardanoNetworkId magic = do
  parsed <- nonNegativeProviderInteger "network magic" magic
  pure $ if parsed == unProtocolMagicId mainnetProtocolMagicId then Mainnet else Testnet (NetworkMagic parsed)

toCardanoSystemStart :: Blockfrost.Genesis -> SystemStart
toCardanoSystemStart Blockfrost.Genesis{_genesisSystemStart} =
  SystemStart $ posixSecondsToUTCTime _genesisSystemStart

data BlockfrostConversion
  = BlockfrostConversion
  { a0 :: NonNegativeInterval
  , rho :: UnitInterval
  , tau :: UnitInterval
  , priceMemory :: NonNegativeInterval
  , priceSteps :: NonNegativeInterval
  , pvtMotionNoConfidence :: UnitInterval
  , pvtCommitteeNormal :: UnitInterval
  , pvtCommitteeNoConfidence :: UnitInterval
  , pvtHardForkInitiation :: UnitInterval
  , pvtPPSecurityGroup :: UnitInterval
  , dvtMotionNoConfidence :: UnitInterval
  , dvtCommitteeNormal :: UnitInterval
  , dvtCommitteeNoConfidence :: UnitInterval
  , dvtUpdateToConstitution :: UnitInterval
  , dvtHardForkInitiation :: UnitInterval
  , dvtPPNetworkGroup :: UnitInterval
  , dvtPPEconomicGroup :: UnitInterval
  , dvtPPTechnicalGroup :: UnitInterval
  , dvtPPGovGroup :: UnitInterval
  , dvtTreasuryWithdrawal :: UnitInterval
  , committeeMinSize :: Blockfrost.Quantity
  , committeeMaxTermLength :: Blockfrost.Quantity
  , govActionLifetime :: Blockfrost.Quantity
  , govActionDeposit :: Integer
  , drepDeposit :: Integer
  , drepActivity :: Blockfrost.Quantity
  , minFeeRefScriptCostPerByte :: NonNegativeInterval
  }

toCardanoGenesisParameters :: MonadIO m => Blockfrost.Genesis -> m (GenesisParameters ShelleyEra)
toCardanoGenesisParameters bfGenesis = do
  protocolParamSlotsPerKESPeriod <- nonNegativeProviderInteger "_genesisSlotsPerKesPeriod" _genesisSlotsPerKesPeriod
  protocolParamUpdateQuorum <- nonNegativeProviderInteger "_genesisUpdateQuorum" _genesisUpdateQuorum
  protocolParamMaxLovelaceSupply <- nonNegativeProviderInteger "_genesisMaxLovelaceSupply" (toInteger _genesisMaxLovelaceSupply)
  protocolParamMaxKESEvolutions <- nonNegativeProviderInteger "_genesisMaxKesEvolutions" _genesisMaxKesEvolutions
  protocolParamEpochLength <- EpochSize <$> nonNegativeProviderInteger "_genesisEpochLength" _genesisEpochLength
  security <- nonNegativeProviderInteger "security parameter" _genesisSecurityParam
  protocolParamSecurity <- maybe (providerFailure "security parameter must be positive") pure (nonZero security)
  protocolParamNetworkId <- toCardanoNetworkId _genesisNetworkMagic
  when (_genesisSlotLength <= 0) $ providerFailure "slot length must be positive"
  when (_genesisEpochLength <= 0) $ providerFailure "epoch length must be positive"
  when (_genesisActiveSlotsCoefficient <= 0 || _genesisActiveSlotsCoefficient > 1) $ providerFailure "active slots coefficient must be in (0,1]"
  pure
    GenesisParameters
      { protocolParamSlotsPerKESPeriod
      , protocolParamUpdateQuorum
      , protocolParamMaxLovelaceSupply
      , protocolParamSecurity
      , protocolParamActiveSlotsCoefficient = _genesisActiveSlotsCoefficient
      , protocolParamSystemStart = posixSecondsToUTCTime _genesisSystemStart
      , protocolParamNetworkId
      , protocolParamMaxKESEvolutions
      , protocolParamEpochLength
      , protocolParamSlotLength = fromIntegral _genesisSlotLength
      , protocolInitialUpdateableProtocolParameters = def
      }
 where
  Blockfrost.Genesis
    { _genesisActiveSlotsCoefficient
    , _genesisUpdateQuorum
    , _genesisMaxLovelaceSupply
    , _genesisNetworkMagic
    , _genesisEpochLength
    , _genesisSystemStart
    , _genesisSlotsPerKesPeriod
    , _genesisSlotLength
    , _genesisMaxKesEvolutions
    , _genesisSecurityParam
    } = bfGenesis

submitTransaction :: MonadIO m => Tx -> BlockfrostClientT m Blockfrost.TxHash
submitTransaction tx = Blockfrost.submitTx $ Blockfrost.CBORString $ fromStrict $ serialiseToCBOR tx

----------------
-- Queries --
----------------

queryEraHistory :: BlockfrostClientT IO EraHistory
queryEraHistory = do
  eras' <- Blockfrost.getNetworkEras
  let eras = filter isEmptyEra eras'
  summary <- traverse mkEra eras
  case nonEmptyFromList summary of
    Nothing ->
      liftIO $ throwIO $ BlockfrostClientError FailedEraHistory
    Just s -> pure $ EraHistory (mkInterpreter $ Summary s)
 where
  mkBound :: MonadIO m => Blockfrost.NetworkEraBound -> m Bound
  mkBound Blockfrost.NetworkEraBound{_boundEpoch, _boundSlot, _boundTime} = do
    boundSlot <- SlotNo <$> nonNegativeProviderInteger "era slot" (toInteger _boundSlot)
    boundEpoch <- EpochNo <$> nonNegativeProviderInteger "era epoch" (toInteger _boundEpoch)
    when (_boundTime < 0) $ providerFailure "era time must be non-negative"
    pure Bound{boundTime = RelativeTime _boundTime, boundSlot, boundEpoch, boundNextPerasRound = boundNextPerasRound initBound}
  mkEraParams :: MonadIO m => Blockfrost.NetworkEraParameters -> m EraParams
  mkEraParams Blockfrost.NetworkEraParameters{_parametersEpochLength, _parametersSlotLength, _parametersSafeZone} = do
    epochLength <- nonNegativeProviderInteger "era epoch length" (toInteger _parametersEpochLength)
    when (epochLength == 0 || _parametersSlotLength <= 0) $ providerFailure "era epoch and slot lengths must be positive"
    pure
      EraParams
        { eraEpochSize = EpochSize epochLength
        , eraSlotLength = mkSlotLength _parametersSlotLength
        , eraSafeZone = StandardSafeZone _parametersSafeZone
        , eraGenesisWin = GenesisWindow _parametersSafeZone
        , eraPerasRoundLength = NoPerasEnabled
        }
  mkEra :: MonadIO m => Blockfrost.NetworkEraSummary -> m EraSummary
  mkEra Blockfrost.NetworkEraSummary{_networkEraStart, _networkEraEnd, _networkEraParameters} = do
    eraStart <- mkBound _networkEraStart
    end <- mkBound _networkEraEnd
    eraParams <- mkEraParams _networkEraParameters
    when (boundSlot end < boundSlot eraStart || boundTime end < boundTime eraStart || boundEpoch end < boundEpoch eraStart) $ providerFailure "era bounds are reversed"
    pure EraSummary{eraStart, eraEnd = EraEnd end, eraParams}
  isEmptyEra
    Blockfrost.NetworkEraSummary
      { _networkEraStart = Blockfrost.NetworkEraBound{_boundTime = boundStart}
      , _networkEraEnd = Blockfrost.NetworkEraBound{_boundTime = boundEnd}
      , _networkEraParameters
      } = boundStart /= 0 && boundEnd /= 0

-- | Query the Blockfrost API to get the 'UTxO' for 'TxIn' and convert to cardano 'UTxO'.
-- Awaits the tx being indexed by Blockfrost (eventual consistency), retrying
-- with 'awaitPolicy' before giving up with 'FailedUTxOForHash'.
queryUTxOByTxIn :: NetworkId -> [TxIn] -> BlockfrostClientT IO UTxO
queryUTxOByTxIn networkId =
  foldMapM (\(TxIn txid _) -> awaitTxUtxos (serialiseToRawBytesHexText txid))
 where
  awaitTxUtxos txHash = do
    Blockfrost.TransactionUtxos{_transactionUtxosOutputs} <-
      awaitOrThrow rightToMaybe (FailedUTxOForHash txHash) (Blockfrost.tryError $ Blockfrost.getTxUtxos (Blockfrost.TxHash txHash))
    foldMapM
      ( \Blockfrost.UtxoOutput{_utxoOutputOutputIndex, _utxoOutputAddress, _utxoOutputAmount, _utxoOutputDataHash, _utxoOutputInlineDatum, _utxoOutputReferenceScriptHash} ->
          do
            txIn <- toCardanoTxIn txHash _utxoOutputOutputIndex
            toCardanoUTxO networkId txIn _utxoOutputAddress _utxoOutputReferenceScriptHash _utxoOutputDataHash _utxoOutputAmount _utxoOutputInlineDatum
      )
      _transactionUtxosOutputs

queryScript :: Text -> BlockfrostClientT IO (Maybe PlutusScript)
queryScript scriptHashTxt = do
  Blockfrost.ScriptCBOR{_scriptCborCbor} <- Blockfrost.getScriptCBOR $ Blockfrost.ScriptHash scriptHashTxt
  case _scriptCborCbor of
    Nothing -> pure Nothing
    Just fullScriptCBOR -> do
      bytes <- either (providerFailure . toText) pure (decodeBase16 fullScriptCBOR :: Either String ByteString)
      Just <$> either (providerFailure . show) pure (deserialiseFromCBOR (proxyToAsType (Proxy @PlutusScript)) bytes)

-- | Query the Blockfrost API for address UTxO and convert to cardano 'UTxO'.
queryUTxO :: NetworkId -> [Address ShelleyAddr] -> BlockfrostClientT IO UTxO
queryUTxO networkId = foldMapM (queryAddressUTxO networkId) . Set.toList . Set.fromList

queryAddressUTxO :: NetworkId -> Address ShelleyAddr -> BlockfrostClientT IO UTxO
queryAddressUTxO networkId addr = do
  let address = Blockfrost.Address $ serialiseAddress addr
  utxoWithAddresses <-
    Blockfrost.allPages (\p -> Blockfrost.getAddressUtxos' address p Blockfrost.def)
      `catchError` \case
        Blockfrost.BlockfrostNotFound _ ->
          pure []
        err ->
          throwError err

  foldMapM
    ( \Blockfrost.AddressUtxo
        { Blockfrost._addressUtxoAddress
        , Blockfrost._addressUtxoTxHash = Blockfrost.TxHash{unTxHash}
        , Blockfrost._addressUtxoOutputIndex
        , Blockfrost._addressUtxoAmount
        , Blockfrost._addressUtxoBlock
        , Blockfrost._addressUtxoDataHash
        , Blockfrost._addressUtxoInlineDatum
        , Blockfrost._addressUtxoReferenceScriptHash
        } ->
          do
            txin <- toCardanoTxIn unTxHash _addressUtxoOutputIndex
            toCardanoUTxO networkId txin _addressUtxoAddress _addressUtxoReferenceScriptHash _addressUtxoDataHash _addressUtxoAmount _addressUtxoInlineDatum
    )
    utxoWithAddresses

queryUTxOFor :: NetworkId -> VerificationKey PaymentKey -> BlockfrostClientT IO UTxO
queryUTxOFor networkId vk =
  case mkVkAddress networkId vk of
    ShelleyAddressInEra addr ->
      queryUTxO networkId [addr]
    ByronAddressInEra{} ->
      liftIO $ throwIO $ BlockfrostClientError ByronAddressNotSupported

-- | Query the Blockfrost API for 'Genesis'
queryGenesisParameters :: BlockfrostClientT IO Blockfrost.Genesis
queryGenesisParameters = Blockfrost.getLedgerGenesis

-- | Query the Blockfrost API for 'Genesis' and convert to cardano 'ChainPoint'.
queryTip :: BlockfrostClientT IO ChainPoint
queryTip = do
  Blockfrost.Block
    { _blockHeight
    , _blockHash
    , _blockSlot
    } <-
    Blockfrost.getLatestBlock
  let slotAndBlockNumber = do
        slot <- _blockSlot
        blockNumber <- _blockHeight
        pure (slot, blockNumber)
  case slotAndBlockNumber of
    Nothing -> pure $ chainTipToChainPoint ChainTipAtGenesis
    Just (slot, height) -> do
      let Blockfrost.BlockHash hash = _blockHash
      headerHash <- parseProviderHex hash
      slotNo <- SlotNo <$> boundedProviderInteger "tip slot" (Blockfrost.unSlot slot)
      tipBlockNo <- BlockNo <$> boundedProviderInteger "tip block number" height
      pure $ chainTipToChainPoint $ ChainTip slotNo headerHash tipBlockNo

queryStakePools ::
  BlockfrostClientT IO (Set PoolId)
queryStakePools = do
  stakePools' <- Blockfrost.listPools
  Set.fromList <$> traverse toCardanoPoolId stakePools'

awaitTransaction :: NetworkId -> Tx -> VerificationKey PaymentKey -> BlockfrostClientT IO UTxO
awaitTransaction networkId tx vk = do
  awaitUTxO networkId [makeShelleyAddress networkId (PaymentCredentialByKey $ verificationKeyHash vk) NoStakeAddress] tx

-- | Run an action with 'awaitPolicy' until the projection yields a result,
-- throwing the given 'BlockfrostException' once retries are exhausted.
-- Blockfrost is eventually consistent, so queries can lag recently submitted
-- transactions.
awaitOrThrow ::
  (a -> Maybe b) ->
  BlockfrostException ->
  BlockfrostClientT IO a ->
  BlockfrostClientT IO b
awaitOrThrow project err action =
  retrying awaitPolicy (\_ -> pure . isNothing . project) (const action)
    >>= maybe (liftIO . throwIO $ BlockfrostClientError err) pure
    . project

-- | Wait for the transaction to be included and return its outputs paying to
-- the given addresses, awaiting until an address query reflects them. An empty
-- result is not a failure: the tx pays nothing to those addresses, and only
-- inclusion is awaited.
awaitUTxO ::
  -- | Network id
  NetworkId ->
  -- | Addresses we are interested in
  [Address ShelleyAddr] ->
  -- | Transaction to await
  Tx ->
  BlockfrostClientT IO UTxO
awaitUTxO networkId addresses tx = do
  awaitIncluded
  unless (UTxO.null wantedUTxO) awaitVisible
  pure wantedUTxO
 where
  txid = txId tx

  wantedUTxO =
    UTxO.filter
      ( \(TxOut addr _ _ _) -> case addr of
          ShelleyAddressInEra sh -> sh `elem` addresses
          ByronAddressInEra{} -> False
      )
      (utxoFromTx tx)

  awaitIncluded = do
    void $ awaitOrThrow rightToMaybe (TimeoutOnUTxO txid) (Blockfrost.tryError $ Blockfrost.getTx (Blockfrost.TxHash $ serialiseToRawBytesHexText txid))

  -- NOTE: The address endpoint lags the tx endpoint, so inclusion alone does
  -- not guarantee the next address query reflects this tx. Wait until it does,
  -- since callers build follow-up transactions from what they query next.
  awaitVisible =
    void $ awaitOrThrow visible (TimeoutOnUTxO txid) (Blockfrost.tryError $ queryUTxO networkId addresses)
   where
    visible = \case
      Right utxo' | UTxO.inputSet wantedUTxO `Set.isSubsetOf` UTxO.inputSet utxo' -> Just ()
      _ -> Nothing
