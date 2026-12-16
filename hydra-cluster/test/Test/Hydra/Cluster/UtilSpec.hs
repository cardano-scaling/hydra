module Test.Hydra.Cluster.UtilSpec where

import Hydra.Node.ActivationDelay qualified as ActivationDelay
import Hydra.Prelude
import Test.Hydra.Prelude (Spec, anyIOException, describe, failAfter, failure, it, shouldBe, shouldNotReturn, shouldReturn, shouldSatisfy, shouldThrow, withTempDir)

import Control.Tracer (emit)
import Control.Tracer.JSON (Tracer (..))
import Hydra.Chain.Direct.Handlers (maxGraceTime)
import Hydra.Cluster.Options (Options (..), parseOptions)
import Hydra.Cluster.Util (
  BlockTime,
  Participant (..),
  Timing (..),
  archiveParticipantKeys,
  generateParticipant,
  leftoverParticipantKeys,
  mkSmokeTiming,
  participantCardanoKeyFile,
  participantHydraKeyFile,
  participantWalletKeyFile,
  sweptParticipantKeysDir,
  withNetworkEnvironment,
 )
import Hydra.Network (Host (..))
import Hydra.Tx.ContestationPeriod qualified as CP
import Hydra.Tx.Crypto (getVerificationKey)
import Hydra.Tx.DepositPeriod qualified as DP
import HydraNode (HydraNodeLog (ConnectingToHydraNode), connectionRetryPolicy, withConnectionToNode)
import Options.Applicative (defaultPrefs, execParserPure, getParseResult, info)
import System.Directory (doesFileExist, listDirectory)
import System.Environment qualified as Env
import System.IO.Error (userError)
import System.Posix (fileMode, getFileStatus, groupModes, intersectFileModes, nullFileMode, otherModes, unionFileModes)

spec :: Spec
spec = do
  smokeTimingSpec
  participantKeySpec

networkTimeoutSpec :: Spec
networkTimeoutSpec = do
  it "announces the mainnet startup budget without an exported backend" $
    withBackend Nothing $
      withCLI "--mainnet" $ do
        messages <- newIORef []
        let host = Host "127.0.0.1" 1
        let tracer = Tracer . emit $ \message -> do
              modifyIORef' messages (<> [message])
              throwIO $ userError "Stop before connecting"
        failAfter 1 (withConnectionToNode tracer 1 host Nothing (const $ pure ()))
          `shouldThrow` anyIOException
        readIORef messages `shouldReturn` [ConnectingToHydraNode 1 host 7200]

  forM_
    [ ("--devnet", "devnet", (200, 0.1))
    , ("--preview", "preview", (300, 1))
    , ("--preprod", "preproduction", (300, 1))
    , ("--mainnet", "mainnet", (7200, 1))
    , ("--blockfrost-preview", "blockfrost", (300, 1))
    , ("--blockfrost-preprod", "blockfrost", (300, 1))
    , ("--blockfrost-mainnet", "blockfrost", (300, 1))
    ]
    $ \(flag, backend, policy) ->
      it ("selects " <> flag <> " despite an invalid inherited backend") $
        withBackend (Just "invalid-inherited-backend") $
          withCLI flag $ do
            Env.lookupEnv "HYDRA_BACKEND" `shouldReturn` Just backend
            connectionRetryPolicy `shouldReturn` policy

  it "restores an unset backend after the command" $
    withBackend Nothing $ do
      withCLI "--mainnet" $ pure ()
      Env.lookupEnv "HYDRA_BACKEND" `shouldReturn` Nothing

  it "restores an inherited backend when the command fails" $
    withBackend (Just "preview") $ do
      withCLI "--mainnet" (throwIO $ userError "Command failed")
        `shouldThrow` anyIOException
      Env.lookupEnv "HYDRA_BACKEND" `shouldReturn` Just "preview"
 where
  withCLI :: String -> IO a -> IO a
  withCLI flag action = do
    let parsed = getParseResult $ execParserPure defaultPrefs (info parseOptions mempty) [flag, "--publish-hydra-scripts"]
    Options{knownNetwork} <- maybe (failure $ "Could not parse " <> flag) pure parsed
    withNetworkEnvironment knownNetwork action

  withBackend :: Maybe String -> IO a -> IO a
  withBackend backend action =
    bracket
      (Env.lookupEnv "HYDRA_BACKEND" <* setBackend backend)
      setBackend
      (const action)

  setBackend :: Maybe String -> IO ()
  setBackend = maybe (Env.unsetEnv "HYDRA_BACKEND") (Env.setEnv "HYDRA_BACKEND")

participantKeySpec :: Spec
participantKeySpec = describe "generateParticipant" $ do
  it "persists every key a recovery would need" $
    withTempDir "participant" $ \dir -> do
      Participant{keyDir} <- generateParticipant dir
      forM_ [participantCardanoKeyFile, participantWalletKeyFile, participantHydraKeyFile] $ \keyFile ->
        doesFileExist (keyFile keyDir) `shouldReturn` True

  it "recovers and archives the keys a killed run left behind" $
    withTempDir "participant" $ \dir -> do
      (map fst <$> leftoverParticipantKeys dir) `shouldReturn` []
      killed <- generateParticipant dir
      leftovers <- leftoverParticipantKeys dir
      map fst leftovers `shouldBe` [keyDir killed]
      map (fmap (map getVerificationKey) . snd) leftovers
        `shouldBe` [Right [cardanoVk killed, walletVk killed]]

      archiveParticipantKeys dir (keyDir killed) `shouldReturn` Right ()
      (map fst <$> leftoverParticipantKeys dir) `shouldReturn` []
      listDirectory (sweptParticipantKeysDir dir) `shouldNotReturn` []

  it "keeps the persisted keys readable only by their owner" $
    withTempDir "participant" $ \dir -> do
      Participant{keyDir} <- generateParticipant dir
      forM_ [participantCardanoKeyFile, participantWalletKeyFile, participantHydraKeyFile] $ \keyFile -> do
        status <- getFileStatus (keyFile keyDir)
        intersectFileModes (fileMode status) (groupModes `unionFileModes` otherModes)
          `shouldBe` nullFileMode

-- | The periods 'mkSmokeTiming' produces are cut close enough to the bounds
-- 'Hydra.Chain.Direct.Handlers' puts on transactions that the failures are not
-- local: too short and the smoke test hangs on a public network for its full
-- timeout, half an hour after anyone was watching.
smokeTimingSpec :: Spec
smokeTimingSpec = describe "mkSmokeTiming" $ do
  it "leaves the increment a window after the deposit activates" $ do
    -- A deposit is dated 'graceTime' ahead of the chain tip, becomes active
    -- 'depositActivation' after that date and expires one 'depositPeriod'
    -- before its deadline, which is set from wall-clock time. With the tip
    -- current -- the worst case -- the window in which the increment can be
    -- posted is 'depositPeriod' - 'graceTime', and because 'Expired' is tested
    -- before 'Active' a deposit with a closed window skips being active
    -- altogether.
    activeWindow (mkSmokeTiming publicBlockTime)
      `shouldSatisfy` (>= 5 * publicBlockTime)

  it "keeps depositPeriod above the increment tx's own grace time" $ do
    -- Independently of the window above, the @Claim@ path of the deposit
    -- validator requires the increment tx's upper bound, @now + min
    -- contestationPeriod maxGraceTime@, to be at or before the deposit deadline.
    let Timing{contestationPeriod, depositPeriod} = mkSmokeTiming publicBlockTime
    DP.toNominalDiffTime depositPeriod
      `shouldSatisfy` (>= min maxGraceTime (CP.toNominalDiffTime contestationPeriod))

  it "gives close and contest transactions several blocks to be included" $ do
    -- They are built with this upper bound and are not resubmitted if they
    -- expire first, so the contestation period cannot be cut arbitrarily.
    -- At 10 * blockTime this still yields maxGraceTime, the same window
    -- 'mkTestTiming' gives, so nothing here is more likely to expire than
    -- before. Below that it starts shrinking, and takes the derived
    -- unsyncedPeriod and Blockfrost's submission retry budget with it.
    let Timing{contestationPeriod} = mkSmokeTiming publicBlockTime
    min maxGraceTime (CP.toNominalDiffTime contestationPeriod)
      `shouldBe` maxGraceTime
 where
  -- Mirrors 'Hydra.HeadLogic.Rules.Chain.Deposits.determineNextDepositStatus' against the bounds
  -- 'Hydra.Chain.Direct.Handlers.draftDepositTx' and
  -- 'Hydra.API.HTTPServer.handleDraftCommitUtxo' put on a deposit.
  activeWindow Timing{depositPeriod, depositActivation} =
    DP.toNominalDiffTime depositPeriod - graceTime
   where
    graceTime =
      max 10 $
        min maxGraceTime $
          min (deadlineOffset / 2) (DP.toNominalDiffTime depositPeriod / 2)

    deadlineOffset =
      ActivationDelay.toNominalDiffTime depositActivation + 2 * DP.toNominalDiffTime depositPeriod

  -- preview, preprod and mainnet all have a 1s slot length and an active slot
  -- coefficient of 0.05.
  publicBlockTime :: BlockTime
  publicBlockTime = 20
