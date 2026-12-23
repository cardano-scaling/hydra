{-# LANGUAGE OverloadedRecordDot #-}

-- | Operational settings parsed after YAML and CLI overrides are combined.
module Hydra.Node.RunConfig (
  RunConfig,
  parseRunConfig,
  runOptions,
  tlsCredentials,
  peerKeyFiles,
  TLSCredentials (..),
) where

import Data.List (nub)
import Hydra.Chain (maximumNumberOfParties)
import Hydra.Node.ApiTransactionTimeout (apiTransactionTimeoutNominalDiffTime)
import Hydra.Node.UnsyncedPeriod (defaultUnsyncedPeriodFor, unsyncedPeriodToNominalDiffTime)
import Hydra.Options
import Hydra.Prelude
import Hydra.Tx.ContestationPeriod qualified as ContestationPeriod
import Hydra.Tx.DepositPeriod qualified as DepositPeriod

-- | The server always receives both credential paths together.
data TLSCredentials = TLSCredentials FilePath FilePath
  deriving stock (Eq, Show)

-- No record fields: callers cannot change the settings after admission.
data RunConfig = RunConfig RunOptions (Maybe TLSCredentials) [(FilePath, FilePath)]
  deriving stock (Eq, Show)

runOptions :: RunConfig -> RunOptions
runOptions (RunConfig options _ _) = options

tlsCredentials :: RunConfig -> Maybe TLSCredentials
tlsCredentials (RunConfig _ credentials _) = credentials

-- | Hydra and Cardano verification key files for each signing peer, in order.
peerKeyFiles :: RunConfig -> [(FilePath, FilePath)]
peerKeyFiles (RunConfig _ _ files) = files

parseRunConfig :: RunOptions -> Either InvalidOptions RunConfig
parseRunConfig options = do
  let hydraKeys = options.hydraVerificationKeys
  when (length hydraKeys + 1 > maximumNumberOfParties) $ Left MaximumNumberOfPartiesExceeded
  when (nub hydraKeys /= hydraKeys) $ Left DuplicatePeerKeys
  pairedKeys <- case options.chainConfig of
    Offline{} -> pure []
    Cardano cfg -> do
      case cfg.chainBackendOptions of
        Direct{} -> pure ()
        Blockfrost BlockfrostOptions{baseUrl} -> when (null baseUrl) $ Left BlockfrostUrlMissing
      when (length cfg.cardanoVerificationKeys + 1 > maximumNumberOfParties) $ Left MaximumNumberOfPartiesExceeded
      when (null cfg.hydraScriptsTxId) $ Left MissingHydraScriptsTxId
      when (length cfg.cardanoVerificationKeys /= length hydraKeys) $ Left CardanoAndHydraKeysMismatch
      when (publishedScriptsNetworkMismatch cfg.hydraScriptsTxId cfg.chainBackendOptions) $ Left NetworkMismatch
      when (nub cfg.cardanoVerificationKeys /= cfg.cardanoVerificationKeys) $ Left DuplicatePeerKeys
      when (ContestationPeriod.toNominalDiffTime cfg.contestationPeriod <= 0) $
        Left $
          InvalidConfiguredPeriod "contestation-period must be positive"
      when (isNothing (DepositPeriod.fromNominalDiffTime (DepositPeriod.toNominalDiffTime cfg.depositPeriod) :: Maybe DepositPeriod.DepositPeriod)) $
        Left $
          InvalidConfiguredPeriod "deposit-period must be a non-negative whole number of milliseconds"
      when (any ((< 0) . unsyncedPeriodToNominalDiffTime) cfg.unsyncedPeriod) $
        Left $
          InvalidConfiguredPeriod "unsynced-period must be non-negative"
      pure $ zip hydraKeys cfg.cardanoVerificationKeys
  when (apiTransactionTimeoutNominalDiffTime options.apiTransactionTimeout < 0) $
    Left $
      InvalidConfiguredPeriod "api-transaction-timeout must be non-negative"
  credentials <- case (options.tlsCertPath, options.tlsKeyPath) of
    (Nothing, Nothing) -> pure Nothing
    (Just cert, Just key) -> pure $ Just $ TLSCredentials cert key
    (Just{}, Nothing) -> Left InvalidTLSCredentials
    (Nothing, Just{}) -> Left InvalidTLSCredentials
  let effective =
        options
          { chainConfig = case options.chainConfig of
              Offline cfg -> Offline cfg
              Cardano cfg -> Cardano cfg{unsyncedPeriod = Just $ fromMaybe (defaultUnsyncedPeriodFor cfg.contestationPeriod) cfg.unsyncedPeriod}
          }
  pure $ RunConfig effective credentials pairedKeys
