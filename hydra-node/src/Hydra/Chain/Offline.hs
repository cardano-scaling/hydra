module Hydra.Chain.Offline where

import Hydra.Prelude

import Cardano.Api.Genesis (fromShelleyGenesis, shelleyGenesisDefaults)
import Cardano.Slotting.Time (SystemStart (SystemStart), mkSlotLength)
import Control.Monad.Class.MonadAsync (link)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as BS
import Hydra.Cardano.Api (
  AsType (..),
  BlockHeader,
  ChainPoint (..),
  GenesisParameters (..),
  Hash,
  SerialiseAsRawBytes (deserialiseFromRawBytes),
  ShelleyEra,
  ShelleyGenesis (..),
  Tx,
  unsafeBlockHeaderHashFromBytes,
 )
import Hydra.Chain (
  Chain (..),
  ChainComponent,
  ChainEvent (..),
  ChainStateHistory,
  OnChainTx (..),
  PostChainTx (..),
  PostTxError (..),
  chainTime,
  initHistory,
 )
import Hydra.Chain.Direct.State (initialChainState)
import Hydra.Ledger.Cardano.Time (slotNoFromUTCTime, slotNoToUTCTime)
import Hydra.Node.Util (checkNonADAAssetsUTxO)
import Hydra.Options (OfflineChainConfig (..), defaultContestationPeriod, defaultDepositPeriod)
import Hydra.Tx (HeadId (..), HeadParameters (..), HeadSeed (..), Party, Snapshot (..), confirmedSignatures, getSnapshot, snapshotUTxO)
import Hydra.Tx.CommittedUTxO (committedUTxO, parseCommittedUTxO)
import Hydra.Tx.DepositPeriod (DepositPeriod (..))
import Hydra.Utils (readJsonFileThrow)

-- | Derived 'HeadId' of offline head from a 'HeadSeed'.
offlineHeadId :: HeadSeed -> HeadId
offlineHeadId (UnsafeHeadSeed seed) = UnsafeHeadId $ "offline-" <> seed

newtype InitialUTxOParseException = InitialUTxOParseException String
  deriving stock (Show)

instance Exception InitialUTxOParseException where
  displayException (InitialUTxOParseException err) =
    "Failed to parse initial UTXO: "
      <> err
      <> ". Example UTXO: "
      <> "{\"1541287c2598ffc682742c961a96343ac64e9b9030e6b03a476bb18c8c50134d#0\":{\"address\":\"addr_test1vqg9ywrpx6e50uam03nlu0ewunh3yrscxmjayurmkp52lfskgkq5k\",\"datum\":null,\"datumhash\":null,\"inlineDatum \":null,\"referenceScript\":null,\"value\":{\"lovelace\":100000000}},\"39786f186d94d8dd0b4fcf05d1458b18cd5fd8c6823364612f4a3c11b77e7cc7#0\":{\"address\":\"addr_test1vru2drx33ev6dt8gfq245r5k0tmy7ngqe79va69de9dxkrg09c7d3\",\"datum\":null,\"datumhash\":null,\"inlineDatum\":null,\"referenceScript\":null,\"value\":{\"lovelace\":100000000}}}"

-- | Load the given genesis file or use defaults specific to the offline mode.
-- Throws: 'InitialUTxOParseException' if the initial UTXO file could not be parsed.
loadGenesisFile :: Maybe FilePath -> IO (GenesisParameters ShelleyEra)
loadGenesisFile ledgerGenesisFile =
  fromShelleyGenesis
    <$> case ledgerGenesisFile of
      Nothing -> do
        now <- getCurrentTime
        pure shelleyGenesisDefaults{sgSystemStart = now}
      Just fp -> do
        jsonVal <- Aeson.eitherDecodeFileStrict fp >>= either fail pure -- just crash if we can't read the file
        case Aeson.parseEither (parseJSON @ShelleyGenesis) jsonVal of
          Right a -> pure a
          Left e -> throwIO $ InitialUTxOParseException e

withOfflineChain ::
  OfflineChainConfig ->
  Party ->
  [Party] ->
  -- | Last known chain state as loaded from persistence.
  ChainStateHistory Tx ->
  ChainComponent Tx IO a
withOfflineChain config party otherParties chainStateHistory callback action = do
  initializeOfflineHead
  genesis <- loadGenesisFile ledgerGenesisFile
  withAsyncLabelled ("offline-chain-tickForever", tickForever genesis callback) $ \tickThread -> do
    link tickThread
    action chainHandle
 where
  OfflineChainConfig
    { offlineHeadSeed = headSeed
    , initialUTxOFile
    , ledgerGenesisFile
    } = config

  headId = offlineHeadId headSeed

  chainHandle :: Chain Tx IO
  chainHandle =
    Chain
      { submitTx = const $ pure ()
      , draftDepositTx = \_ _ _ _ _ _ -> pure $ Left FailedToConstructDepositTx{failureReason = "not implemented"}
      , postTx = \case
          -- Simulate on-chain confirmation of increment by immediately emitting
          -- OnIncrementTx. This allows the offline head to go through the full
          -- deposit snapshot flow
          IncrementTx{depositTxId, incrementingSnapshot} ->
            callback $
              Observation
                { newChainState = initialChainState
                , observedTx =
                    OnIncrementTx
                      { headId
                      , newVersion = version (getSnapshot incrementingSnapshot) + 1
                      , depositTxId
                      , snapshotNumber = number (getSnapshot incrementingSnapshot)
                      , signatures = confirmedSignatures incrementingSnapshot
                      }
                }
          _ -> pure ()
      , checkNonADAAssets = checkNonADAAssetsUTxO . snapshotUTxO . getSnapshot
      }

  initializeOfflineHead = do
    let emptyChainStateHistory = initHistory initialChainState

    -- if we don't have a chainStateHistory to restore from disk from, start a new one
    when (chainStateHistory == emptyChainStateHistory) $ do
      initialUTxO <- readJsonFileThrow parseJSON initialUTxOFile
      deposits <- either (throwIO . InitialUTxOParseException . ("Unsupported output: " <>) . show) pure $ parseCommittedUTxO initialUTxO
      callback $
        Observation
          { newChainState = initialChainState
          , observedTx =
              OnInitTx
                { headId
                , headSeed
                , headParameters =
                    HeadParameters
                      { parties = sort (party : otherParties)
                      , -- NOTE: These are irrelevant in offline mode.
                        contestationPeriod = defaultContestationPeriod
                      , depositPeriod = defaultDepositPeriod
                      }
                , participants = []
                }
          }

      depositTxId <- case deserialiseFromRawBytes AsTxId $ BS.replicate 32 0 of
        Left e -> error $ "Failed to mock offline deposit: " <> show e
        Right x -> pure x
      -- Set timestamps so the deposit is immediately Active on the first chain
      -- tick. The deposit period used by HeadLogic is 'defaultDepositPeriod'
      -- (because no override via OfflineChainConfig).
      now <- getCurrentTime
      let depositBuffer = 2 * toNominalDiffTime defaultDepositPeriod
      callback $
        Observation
          { newChainState = initialChainState
          , observedTx =
              OnDepositTx
                { headId
                , depositTxId
                , deposited = committedUTxO deposits
                , created = addUTCTime (-depositBuffer) now
                , deadline = addUTCTime depositBuffer now
                }
          }

-- | Continuously produces offline chain ticks according to wall-clock time.
-- Each tick is aligned with the expected slot time, ensuring the node
-- state stays synchronized with the offline chain.
-- This prevents the node from violating the configured unsynced period
-- which guarantees that client and network inputs are always processed safely.
tickForever :: GenesisParameters ShelleyEra -> (ChainEvent Tx -> IO ()) -> IO ()
tickForever genesis callback = do
  initialSlot <- slotNoFromUTCTime systemStart slotLength <$> getCurrentTime
  traverse_ nextTick [initialSlot ..]
 where
  nextTick upcomingSlot = do
    let timeToSleepUntil = slotNoToUTCTime systemStart slotLength upcomingSlot
    sleepDelay <- diffUTCTime timeToSleepUntil <$> getCurrentTime
    threadDelay $ realToFrac sleepDelay
    let point = ChainPoint upcomingSlot offlineBlockHash
    callback $
      Tick
        { chainTime = timeToSleepUntil
        , chainPoint = point
        }
  systemStart = SystemStart protocolParamSystemStart

  slotLength = mkSlotLength protocolParamSlotLength

  GenesisParameters
    { protocolParamSlotLength
    , protocolParamSystemStart
    } = genesis

offlineBlockHash :: Hash BlockHeader
offlineBlockHash = unsafeBlockHeaderHashFromBytes "offline-blockhash-00000000000000"
