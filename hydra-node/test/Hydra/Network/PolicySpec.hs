module Hydra.Network.PolicySpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Binary (decodeFull', serialize')
import Cardano.Crypto.Util (SignableRepresentation (getSignableRepresentation))
import Control.Concurrent.Class.MonadSTM (modifyTVar', readTVarIO, retry, writeTVar)
import Control.Tracer (Tracer (..), emit, nullTracer)
import Data.Aeson.Types (parseEither)
import Data.Map.Strict qualified as Map
import Data.Secret (Secret)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Yaml qualified as Yaml
import Hydra.Network.Authenticate (Signed (..))
import Hydra.Network.Policy
import Hydra.Tx (Party, deriveParty)
import Hydra.Tx.Crypto (HydraKey, SigningKey, sign)
import Hydra.UserValidationRules (MintingOnL2Rule (..), PolicyRule (..), UserValidationRules (..), parsePolicyFile)
import Test.Hydra.Tx.Fixture (alice, aliceSk, bob, bobSk, carol, carolSk)
import Test.Util (shouldRunInSim)

spec :: Spec
spec = do
  describe "policy fingerprint" $ do
    it "is a 32-byte hash rendered as lowercase hexadecimal" $ do
      let PolicyFingerprint digest = policyFingerprint unrestricted
      Text.length digest `shouldBe` 64
      digest `shouldSatisfy` Text.all (`elem` ("0123456789abcdef" :: String))

    it "includes every policy field" $ do
      let variants =
            [ unrestricted{policyRule = Just ForbidAnyPolicy}
            , unrestricted{l2MintingRule = ForbidMinting}
            , unrestricted{maxUTxOCount = Just 1}
            , unrestricted{maxOutputValueAssets = Just 1}
            , unrestricted{maxDatumSize = Just 1}
            , unrestricted{allowedScriptAddresses = Just Set.empty}
            , unrestricted{allowedDeposits = Just Set.empty}
            ]
      forM_ variants $ \rules ->
        policyFingerprint rules `shouldNotBe` policyFingerprint unrestricted

    it "normalizes the two ways to forbid policy IDs" $
      policyFingerprint unrestricted{policyRule = Just ForbidAnyPolicy}
        `shouldBe` policyFingerprint unrestricted{policyRule = Just $ AllowOnlyPolicies Set.empty}

    it "ignores YAML formatting, set order, and explicit defaults" $ do
      let a = Text.replicate 56 "a"
          b = Text.replicate 56 "b"
          firstPolicy = decodePolicy $ encodeUtf8 $ "head-policy:\n  max-utxo-count: 2\n  allowed-assets: [" <> a <> ", " <> b <> "]\n"
          secondPolicy = decodePolicy $ encodeUtf8 $ "# Same policy\nhead-policy: {allowed-assets: [" <> b <> ", " <> a <> "], l2-minting: allowed, max-utxo-count: 2}\n"
      firstPolicy `shouldSatisfy` isRight
      secondPolicy `shouldSatisfy` isRight
      (policyFingerprint <$> firstPolicy) `shouldBe` (policyFingerprint <$> secondPolicy)

    it "changes when a configured limit changes" $
      policyFingerprint unrestricted{maxUTxOCount = Just 1}
        `shouldNotBe` policyFingerprint unrestricted{maxUTxOCount = Just 2}

  it "preserves the original configured-policy encoding and signed bytes" $ do
    let declaration = PolicyAnnouncement "peer-session" (Just policy) (Map.singleton alice "alice-new:0")
        original =
          serialize' ("PolicyAnnouncement" :: Text)
            <> serialize' ("peer-session" :: Text)
            <> serialize' policy
            <> serialize' (Map.singleton alice ("alice-new:0" :: Text))
    serialize' declaration `shouldBe` original
    getSignableRepresentation declaration `shouldBe` original
    decodeFull' original `shouldBe` Right declaration

  it "roundtrips signed declarations with and without a policy through CBOR" $
    forM_ [Nothing, Just policy] $ \fingerprint -> do
      let declaration = PolicyAnnouncement "peer-session" fingerprint (Map.singleton alice "alice-new:0")
          signed = Signed declaration (sign bobSk declaration) bob
      decodeFull' (serialize' signed) `shouldBe` Right signed

  describe "startup agreement" $ do
    forM_
      [ ("no policies", Nothing, Nothing)
      , ("matching policies", Just policy, Just policy)
      , ("only Alice configured", Just policy, Nothing)
      , ("only Bob configured", Nothing, Just policy)
      ]
      $ \(policyCase, alicePolicy, bobPolicy) ->
        it ("checks fresh Init agreement on both nodes with " <> policyCase) $ do
          statuses <- shouldRunInSim $ timeout 20 $ do
            store <- newStore []
            aliceAgreement <- newPolicyAgreement alice [bob] alicePolicy
            bobAgreement <- newPolicyAgreement bob [alice] bobPolicy
            withAsyncLabelled ("alice", runPolicyAgreement nullTracer aliceSk "alice" aliceAgreement store) $ \_ ->
              withAsyncLabelled ("bob", runPolicyAgreement nullTracer bobSk "bob" bobAgreement store) $ \_ ->
                concurrentlyLabelled
                  ("alice-init", checkPolicyAgreement aliceAgreement)
                  ("bob-init", checkPolicyAgreement bobAgreement)
          let expected ours theirs peer
                | ours == theirs = PolicyAgreementReached ours
                | otherwise = PolicyAgreementPending ours [] [(peer, theirs)]
          statuses `shouldBe` Just (expected alicePolicy bobPolicy bob, expected bobPolicy alicePolicy alice)

    it "starts a single-party node immediately" $ do
      elapsed <- shouldRunInSim $ do
        store <- newStore []
        start <- getMonotonicTime
        withPolicyAgreement nullTracer aliceSk [] (Just policy) "alice-new" store $ pure ()
        end <- getMonotonicTime
        pure $ diffTime end start
      elapsed `shouldBe` 0

    it "waits for every party, then runs the action" $ do
      (early, completed) <- shouldRunInSim $ do
        store <- newStore []
        started <- newLabelledTVarIO "started" False
        concurrentlyLabelled
          ( "alice"
          , withPolicyAgreement nullTracer aliceSk [bob, carol] (Just policy) "alice-new" store $
              atomically $
                writeTVar started True
          )
          ( "peers"
          , do
              publish store $ response bobSk bob policy "alice-new"
              threadDelay 10
              early <- readTVarIO started
              publish store $ response carolSk carol policy "alice-new"
              pure early
          )
          >>= \(_, early) -> (early,) <$> readTVarIO started
      early `shouldBe` False
      completed `shouldBe` True

    it "polls every five seconds without repeating unchanged status or announcements" $ do
      (result, logs, pollTimes, announcements) <- shouldRunInSim $ do
        (tracer, readLogs) <- newPolicyTracer
        polls <- newLabelledTVarIO "policy-poll-times" []
        writes <- newLabelledTVarIO "policy-publications" (0 :: Int)
        start <- getMonotonicTime
        let store =
              PolicyStore
                { publish = const $ atomically $ modifyTVar' writes (+ 1)
                , load = do
                    now <- getMonotonicTime
                    atomically $ modifyTVar' polls (<> [diffTime now start])
                    pure []
                }
        result <- timeout 16 $ withPolicyAgreement tracer aliceSk [bob] (Just policy) "alice-new" store $ atomically retry
        (result,,,) <$> readLogs <*> readTVarIO polls <*> readTVarIO writes
      result `shouldBe` Nothing
      logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] []]
      pollTimes `shouldBe` [0, 5, 10, 15]
      announcements `shouldBe` 1

    it "keeps waiting for a different policy beyond five minutes" $ do
      (result, logs, started) <- shouldRunInSim $ do
        (tracer, readLogs) <- newPolicyTracer
        store <- newStore [response bobSk bob otherPolicy "alice-new"]
        started <- newLabelledTVarIO "started" False
        result <-
          timeout 310 $
            withPolicyAgreement tracer aliceSk [bob] (Just policy) "alice-new" store $
              atomically $
                writeTVar started True
        (result,,) <$> readLogs <*> readTVarIO started
      result `shouldBe` Nothing
      logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] [], PolicyAgreementPending (Just policy) [] [(bob, Just otherPolicy)]]
      started `shouldBe` False

    it "keeps waiting when the store is unreachable" $ do
      (result, logs, started) <- shouldRunInSim $ do
        (tracer, readLogs) <- newPolicyTracer
        store <- newStore []
        started <- newLabelledTVarIO "started" False
        result <-
          timeout 310 $
            withPolicyAgreement tracer aliceSk [bob] (Just policy) "alice-new" store{publish = const $ atomically retry} $
              atomically $
                writeTVar started True
        (result,,) <$> readLogs <*> readTVarIO started
      result `shouldBe` Nothing
      logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] []]
      started `shouldBe` False

    it "reaches agreement when a peer aligns after five minutes" $ do
      (result, elapsed, logs) <- shouldRunInSim $ do
        (tracer, readLogs) <- newPolicyTracer
        store <- newStore [response bobSk bob otherPolicy "alice-new"]
        start <- getMonotonicTime
        result <-
          timeout 320 $
            concurrentlyLabelled_
              ("align", threadDelay 306 >> publish store (response bobSk bob policy "alice-new"))
              ("alice", withPolicyAgreement tracer aliceSk [bob] (Just policy) "alice-new" store $ pure ())
        end <- getMonotonicTime
        (result,diffTime end start,) <$> readLogs
      result `shouldBe` Just ()
      elapsed `shouldBe` 310
      logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] [], PolicyAgreementPending (Just policy) [] [(bob, Just otherPolicy)], PolicyAgreementReached (Just policy)]

    it "continues polling after agreement and notices a restarted or mismatched peer" $
      forM_ ["mismatched policy", "missing acknowledgement"] $ \(reason :: Text) -> do
        let (declaration, pendingLog) = case reason of
              "mismatched policy" -> (response bobSk bob otherPolicy "alice-new", PolicyAgreementPending (Just policy) [] [(bob, Just otherPolicy)])
              _ -> (response bobSk bob policy "alice-old", PolicyAgreementPending (Just policy) [bob] [])
        (logs, pollTimes) <- shouldRunInSim $ do
          (tracer, readLogs) <- newPolicyTracer
          store <- newStore []
          polls <- newLabelledTVarIO "policy-poll-times" []
          start <- getMonotonicTime
          let recordingStore =
                store
                  { load = do
                      now <- getMonotonicTime
                      atomically $ modifyTVar' polls (<> [diffTime now start])
                      load store
                  }
          withAsyncLabelled
            ("alice", withPolicyAgreement tracer aliceSk [bob] (Just policy) "alice-new" recordingStore $ atomically retry)
            $ \_ -> do
              threadDelay 1
              publish store $ response bobSk bob policy "alice-new"
              threadDelay 5
              publish store declaration
              threadDelay 65
              publish store $ response bobSk bob policy "alice-new"
              threadDelay 65
          (,) <$> readLogs <*> readTVarIO polls
        logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] [], PolicyAgreementReached (Just policy), pendingLog, PolicyAgreementReached (Just policy)]
        pollTimes `shouldBe` [0, 5 .. 135]

    forM_ ["stale session", "unknown party", "forged signature"] $ \reason ->
      it ("does not accept a " <> reason) $ do
        (result, logs, started) <- shouldRunInSim $ do
          (tracer, readLogs) <- newPolicyTracer
          let declaration = case reason of
                "stale session" -> response bobSk bob policy "alice-old"
                "unknown party" -> response carolSk carol policy "alice-new"
                _ -> response carolSk bob policy "alice-new"
          store <- newStore [declaration]
          started <- newLabelledTVarIO "started" False
          result <-
            timeout 11 $
              withPolicyAgreement tracer aliceSk [bob] (Just policy) "alice-new" store $
                atomically $
                  writeTVar started True
          (result,,) <$> readLogs <*> readTVarIO started
        result `shouldBe` Nothing
        logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] []]
        started `shouldBe` False

    it "bounds a fresh policy check without retaining any client command" $ do
      (elapsed, result) <- shouldRunInSim $ do
        agreement <- newPolicyAgreement alice [bob] (Just policy)
        start <- getMonotonicTime
        result <- checkPolicyAgreement agreement
        end <- getMonotonicTime
        pure (diffTime end start, result)
      elapsed `shouldBe` 15
      result `shouldBe` PolicyAgreementPending (Just policy) [bob] []

    it "allows concurrent fresh checks to share newer signed replies" $ do
      results <- shouldRunInSim $ do
        store <- newStore []
        aliceAgreement <- newPolicyAgreement alice [bob] (Just policy)
        bobAgreement <- newPolicyAgreement bob [alice] (Just policy)
        withAsyncLabelled ("alice", runPolicyAgreement nullTracer aliceSk "alice" aliceAgreement store) $ \_ ->
          withAsyncLabelled ("bob", runPolicyAgreement nullTracer bobSk "bob" bobAgreement store) $ \_ ->
            concurrentlyLabelled
              ("first-client", checkPolicyAgreement aliceAgreement)
              ("second-client", checkPolicyAgreement aliceAgreement)
      results `shouldBe` (PolicyAgreementReached (Just policy), PolicyAgreementReached (Just policy))

    it "requires a new acknowledgement for each Init and rejects saved agreement" $ do
      statuses <- shouldRunInSim $ do
        store <- newStore [response bobSk bob policy "alice-new"]
        agreement <- newPolicyAgreement alice [bob] (Just policy)
        withAsyncLabelled ("alice", runPolicyAgreement nullTracer aliceSk "alice-new" agreement store) $ \_ -> do
          threadDelay 1
          previous <- readTVarIO $ agreementStatus agreement
          atomically $ refreshAgreement agreement
          threadDelay 6
          stale <- readTVarIO $ agreementStatus agreement
          let declaration = PolicyAnnouncement "bob-session" (Just policy) (Map.singleton alice "alice-new:1")
          publish store $ Signed declaration (sign bobSk declaration) bob
          threadDelay 5
          fresh <- readTVarIO $ agreementStatus agreement
          atomically $ refreshAgreement agreement
          threadDelay 6
          next <- readTVarIO $ agreementStatus agreement
          pure [previous, stale, fresh, next]
      statuses
        `shouldBe` [ PolicyAgreementReached (Just policy)
                   , PolicyAgreementPending (Just policy) [bob] []
                   , PolicyAgreementReached (Just policy)
                   , PolicyAgreementPending (Just policy) [bob] []
                   ]

    it "does not install a stale load result after Init refreshes the challenge" $ do
      status <- shouldRunInSim $ do
        agreement <- newPolicyAgreement alice [bob] (Just policy)
        let store =
              PolicyStore
                { publish = const $ pure ()
                , load = threadDelay 10 >> pure [response bobSk bob policy "alice-new"]
                }
        withAsyncLabelled ("alice", runPolicyAgreement nullTracer aliceSk "alice-new" agreement store) $ \_ -> do
          threadDelay 1
          atomically $ refreshAgreement agreement
          threadDelay 10
          readTVarIO $ agreementStatus agreement
      status `shouldBe` PolicyAgreementPending (Just policy) [bob] []

    it "allows all parties to restart with a new policy" $ do
      completed <- shouldRunInSim $ do
        store <- newStore [response bobSk bob policy "alice-old"]
        started <- newLabelledTVarIO "started" Set.empty
        let mark party = atomically $ modifyTVar' started (Set.insert party)
        void $
          concurrentlyLabelled
            ("alice", withPolicyAgreement nullTracer aliceSk [bob] (Just otherPolicy) "alice-new" store $ mark alice >> threadDelay 3)
            ("bob", withPolicyAgreement nullTracer bobSk [alice] (Just otherPolicy) "bob-new" store $ mark bob >> threadDelay 3)
        readTVarIO started
      completed `shouldBe` Set.fromList [alice, bob]

    it "keeps acknowledging peers that restart after this node is ready" $ do
      completed <- shouldRunInSim $ timeout 180 $ do
        store <- newStore []
        started <- newLabelledTVarIO "started" False
        void $
          concurrentlyLabelled
            ("alice", withPolicyAgreement nullTracer aliceSk [bob] (Just policy) "alice-new" store $ threadDelay 150)
            ( "bob"
            , do
                withPolicyAgreement nullTracer bobSk [alice] (Just policy) "bob-first" store $ threadDelay 3
                withPolicyAgreement nullTracer bobSk [alice] (Just policy) "bob-second" store $
                  atomically $
                    writeTVar started True
            )
        readTVarIO started
      completed `shouldBe` Just True

withPolicyAgreement ::
  (MonadAsync m, MonadDelay m, MonadLabelledSTM m) =>
  Tracer m PolicyLog ->
  Secret (SigningKey HydraKey) ->
  [Party] ->
  Maybe PolicyFingerprint ->
  Text ->
  PolicyStore m ->
  m () ->
  m ()
withPolicyAgreement tracer key parties fingerprint session store action = do
  agreement <- newPolicyAgreement (deriveParty key) parties fingerprint
  withAsyncLabelled ("policy-monitor", runPolicyAgreement tracer key session agreement store) $ \_ -> do
    atomically $
      readTVar (agreementStatus agreement) >>= \case
        PolicyAgreementReached{} -> pure ()
        _ -> retry
    action

newPolicyTracer :: MonadLabelledSTM m => m (Tracer m PolicyLog, m [PolicyLog])
newPolicyTracer = do
  logs <- newLabelledTVarIO "policy-logs" []
  pure (Tracer . emit $ \entry -> atomically $ modifyTVar' logs (entry :), reverse <$> readTVarIO logs)

newStore :: MonadLabelledSTM m => [Signed PolicyAnnouncement] -> m (PolicyStore m)
newStore initial = do
  entries <- newLabelledTVarIO "policy-store" $ Map.fromList [(party, declaration) | declaration@Signed{party} <- initial]
  pure
    PolicyStore
      { publish = \declaration@Signed{party} -> atomically $ modifyTVar' entries (Map.insert party declaration)
      , load = Map.elems <$> readTVarIO entries
      }

response :: Secret (SigningKey HydraKey) -> Party -> PolicyFingerprint -> Text -> Signed PolicyAnnouncement
response key party fingerprint challenge =
  let declaration = PolicyAnnouncement "peer-session" (Just fingerprint) (Map.singleton alice $ challenge <> ":0")
   in Signed declaration (sign key declaration) party

policy, otherPolicy :: PolicyFingerprint
policy = PolicyFingerprint $ Text.replicate 64 "a"
otherPolicy = PolicyFingerprint $ Text.replicate 64 "b"

unrestricted :: UserValidationRules
unrestricted = UserValidationRules Nothing AllowMinting Nothing Nothing Nothing Nothing Nothing

decodePolicy :: ByteString -> Either String UserValidationRules
decodePolicy bytes = first show (Yaml.decodeEither' bytes) >>= parseEither parsePolicyFile
