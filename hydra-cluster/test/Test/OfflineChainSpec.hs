-- | Test suite covering the Hydra.Chain.Offline chain implementation in
-- hydra-node. Part of hydra-cluster as it uses files from config/
module Test.OfflineChainSpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Api.UTxO qualified as UTxO
import Control.Concurrent.Class.MonadSTM (modifyTVar', newTChanIO, readTChan, readTVarIO, writeTChan)
import Control.Lens ((^?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Lens (key, _Number)
import Hydra.Cardano.Api (Tx, UTxO, txOutAddress, pattern ByronAddressInEra)
import Hydra.Chain (ChainCallback, ChainEvent (..), ChainStateHistory, OnChainTx (..), initHistory)
import Hydra.Chain.ChainState (chainPointSlot)
import Hydra.Chain.Direct.State (initialChainState)
import Hydra.Chain.Offline (InitialUTxOParseException (..), withOfflineChain)
import Hydra.Cluster.Fixture (alice)
import Hydra.Cluster.Util (readConfigFile)
import Hydra.Options (OfflineChainConfig (..))
import System.FilePath ((</>))
import Test.Hydra.Tx.Gen (genTxOut, genTxOutWithReferenceScript, genUTxO)
import Test.QuickCheck (generate)

spec :: Spec
spec = do
  forM_ [True, False] $ \byron ->
    it (if byron then "rejects initial Byron outputs before emitting events" else "rejects initial reference scripts before emitting events") $
      withTempDir "hydra-cluster" $ \tmpDir -> do
        input <- generate arbitrary
        output <-
          if byron
            then do
              address <- generate arbitrary
              out <- generate genTxOut
              pure out{txOutAddress = ByronAddressInEra address}
            else generate genTxOutWithReferenceScript
        let initialUTxOFile = tmpDir </> "utxo.json"
            config = OfflineChainConfig{offlineHeadSeed = "test", initialUTxOFile, ledgerGenesisFile = Nothing}
        Aeson.encodeFile initialUTxOFile (UTxO.singleton input output)
        observed <- newIORef ([] :: [ChainEvent Tx])
        withOfflineChain config alice [] noHistory (\event -> modifyIORef' observed (event :)) (const $ pure ())
          `shouldThrow` \InitialUTxOParseException{} -> True
        readIORef observed `shouldReturn` []

  it "does derive head id from provided seed" $ do
    withTempDir "hydra-cluster" $ \tmpDir -> do
      Aeson.encodeFile (tmpDir </> "utxo.json") (mempty @UTxO)
      let offlineConfig =
            OfflineChainConfig
              { offlineHeadSeed = "test"
              , initialUTxOFile = tmpDir </> "utxo.json"
              , ledgerGenesisFile = Nothing
              }
      (callback, waitNext) <- monitorCallbacks
      headId1 <- withOfflineChain offlineConfig alice [] noHistory callback $ \_chain ->
        waitMatch waitNext 2 $ \case
          Observation{observedTx = OnInitTx{headId}} -> pure headId
          _ -> Nothing

      headId2 <- withOfflineChain offlineConfig{offlineHeadSeed = "test2"} alice [] noHistory callback $ \_chain ->
        waitMatch waitNext 2 $ \case
          Observation{observedTx = OnInitTx{headId}} -> pure headId
          _ -> Nothing

      headId1 `shouldNotBe` headId2

  it "does deposit the initial utxo" $ do
    withTempDir "hydra-cluster" $ \tmpDir -> do
      utxo <- generate genUTxO
      Aeson.encodeFile (tmpDir </> "utxo.json") utxo
      let offlineConfig =
            OfflineChainConfig
              { offlineHeadSeed = "test"
              , initialUTxOFile = tmpDir </> "utxo.json"
              , ledgerGenesisFile = Nothing
              }
      (callback, waitNext) <- monitorCallbacks
      withOfflineChain offlineConfig alice [] noHistory callback $ \_chain -> do
        utxoObserved <- waitMatch waitNext 2 $ \case
          Observation{observedTx = OnDepositTx{deposited}} -> pure deposited
          _ -> Nothing
        utxoObserved `shouldBe` utxo

  it "does start on slot 0 with no genesis" $ do
    withTempDir "hydra-cluster" $ \tmpDir -> do
      Aeson.encodeFile (tmpDir </> "utxo.json") (mempty @UTxO)
      let offlineConfig =
            OfflineChainConfig
              { offlineHeadSeed = "test"
              , initialUTxOFile = tmpDir </> "utxo.json"
              , ledgerGenesisFile = Nothing
              }
      (callback, waitNext) <- monitorCallbacks
      withOfflineChain offlineConfig alice [] noHistory callback $ \_chain -> do
        -- Expect to see a tick of slot 1 within 2 seconds
        waitMatch waitNext 2 $ \case
          Tick{chainPoint} -> guard $ chainPointSlot chainPoint > 0
          _ -> Nothing

  it "does not start on slot 0 with real genesis file" $ do
    withTempDir "hydra-cluster" $ \tmpDir -> do
      Aeson.encodeFile (tmpDir </> "utxo.json") (mempty @UTxO)
      readConfigFile ("devnet" </> "genesis-shelley.json")
        >>= writeFileBS (tmpDir </> "genesis.json")
      let offlineConfig =
            OfflineChainConfig
              { offlineHeadSeed = "test"
              , initialUTxOFile = tmpDir </> "utxo.json"
              , ledgerGenesisFile = Just $ tmpDir </> "genesis.json"
              }
      (callback, waitNext) <- monitorCallbacks
      withOfflineChain offlineConfig alice [] noHistory callback $ \_chain -> do
        -- Should not start at 0
        waitMatch waitNext 1 $ \case
          Tick{chainPoint} -> guard $ chainPointSlot chainPoint > 1000
          _ -> Nothing
        -- Should produce ticks on each slot, which is defined by genesis.json
        Just slotLength <- readFileBS (tmpDir </> "genesis.json") >>= \bs -> pure $ bs ^? key "slotLength" . _Number
        slotTime <-
          waitNext >>= \case
            Tick{chainTime} -> pure chainTime
            e -> failure $ "unexpected " <> show e
        nextSlotTime <-
          waitNext >>= \case
            Tick{chainTime} -> pure chainTime
            e -> failure $ "unexpected " <> show e
        addUTCTime (realToFrac slotLength) slotTime `shouldBe` nextSlotTime

-- * Helpers

noHistory :: ChainStateHistory Tx
noHistory = initHistory initialChainState

monitorCallbacks :: IO (ChainCallback tx IO, IO (ChainEvent tx))
monitorCallbacks = do
  eventChan <- newTChanIO
  let callback event = atomically $ writeTChan eventChan event
  let waitNext = atomically $ readTChan eventChan
  pure (callback, waitNext)

-- XXX: Dry with the other waitMatch utilities
waitMatch :: (HasCallStack, ToJSON a) => IO a -> DiffTime -> (a -> Maybe b) -> IO b
waitMatch waitNext seconds match = do
  seen <- newLabelledTVarIO "wait-match-seen" []
  timeout seconds (go seen) >>= \case
    Just x -> pure x
    Nothing -> do
      msgs <- readTVarIO seen
      failure $
        toString $
          unlines
            [ "waitMatch did not match a value within " <> show seconds
            , "seen values:"
            , unlines (decodeUtf8 . toStrict . Aeson.encode <$> msgs)
            ]
 where
  go seen = do
    a <- waitNext
    atomically (modifyTVar' seen (a :))
    case match a of
      Just b -> pure b
      Nothing -> go seen
