module Hydra.Network.PolicySpec where

import Hydra.Prelude
import Test.Hydra.Prelude

import Cardano.Binary (decodeFull', serialize')
import Cardano.Crypto.Util (SignableRepresentation (getSignableRepresentation))
import Control.Concurrent.Class.MonadSTM (check, modifyTVar', readTVarIO, retry, writeTVar)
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
            , unrestricted{allowedDepositSigners = Just Set.empty}
            ]
      forM_ variants $ \rules ->
        policyFingerprint rules `shouldNotBe` policyFingerprint unrestricted

    it "preserves existing fingerprints without a signer rule" $ do
      policyFingerprint unrestricted
        `shouldBe` PolicyFingerprint "47669e198e23e04c68f5630ad357fed12218cc30cdd9e6ba89a9ee2bf3b97104"
      policyFingerprint unrestricted{allowedDeposits = Just Set.empty}
        `shouldBe` PolicyFingerprint "9edda87d606951315f39cdb69b8175a186d88fbe01edbf2a8bbf469df1bd28e4"

    it "fingerprints the signer set independently of order and duplicates" $ do
      let a = Text.replicate 56 "a"
          b = Text.replicate 56 "b"
          fingerprintFor hashes = policyFingerprint <$> decodePolicy (encodeUtf8 $ "head-policy: {deposit-signers: [" <> Text.intercalate ", " hashes <> "]}")
      fingerprintFor [a, b] `shouldSatisfy` isRight
      fingerprintFor [a, b] `shouldBe` fingerprintFor [b, a, b]
      fingerprintFor [a] `shouldNotBe` fingerprintFor [b]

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
          statuses <- shouldRunInSim $ timeout 1 $ do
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

    it "does not poll or repeat unchanged status or announcements" $ do
      (result, logs, readTimes, announcements) <- shouldRunInSim $ do
        (tracer, readLogs) <- newPolicyTracer
        readsAt <- newLabelledTVarIO "policy-read-times" []
        writes <- newLabelledTVarIO "policy-publications" (0 :: Int)
        start <- getMonotonicTime
        let store =
              PolicyStore
                { publish = const $ atomically $ modifyTVar' writes (+ 1)
                , load = do
                    now <- getMonotonicTime
                    atomically $ modifyTVar' readsAt (<> [diffTime now start])
                    pure ([], retry)
                }
        result <- timeout 16 $ withPolicyAgreement tracer aliceSk [bob] (Just policy) "alice-new" store $ atomically retry
        (result,,,) <$> readLogs <*> readTVarIO readsAt <*> readTVarIO writes
      result `shouldBe` Nothing
      logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] []]
      readTimes `shouldBe` [0]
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
      elapsed `shouldBe` 306
      logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] [], PolicyAgreementPending (Just policy) [] [(bob, Just otherPolicy)], PolicyAgreementReached (Just policy)]

    it "continues watching after agreement and notices a restarted or mismatched peer" $
      forM_ ["mismatched policy", "missing acknowledgement"] $ \(reason :: Text) -> do
        let (declaration, pendingLog) = case reason of
              "mismatched policy" -> (response bobSk bob otherPolicy "alice-new", PolicyAgreementPending (Just policy) [] [(bob, Just otherPolicy)])
              _ -> (response bobSk bob policy "alice-old", PolicyAgreementPending (Just policy) [bob] [])
        (logs, readTimes) <- shouldRunInSim $ do
          (tracer, readLogs) <- newPolicyTracer
          store <- newStore []
          readsAt <- newLabelledTVarIO "policy-read-times" []
          start <- getMonotonicTime
          let recordingStore =
                store
                  { load = do
                      now <- getMonotonicTime
                      atomically $ modifyTVar' readsAt (<> [diffTime now start])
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
          (,) <$> readLogs <*> readTVarIO readsAt
        logs `shouldBe` [PolicyAgreementPending (Just policy) [bob] [], PolicyAgreementReached (Just policy), pendingLog, PolicyAgreementReached (Just policy)]
        readTimes `shouldBe` [0, 0, 1, 1, 6, 71]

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
      elapsed `shouldBe` 2
      result `shouldBe` PolicyAgreementPending (Just policy) [bob] []

    it "waits for outstanding replies after receiving a policy mismatch" $ do
      (elapsed, result) <- shouldRunInSim $ do
        store <- newStore []
        aliceAgreement <- newPolicyAgreement alice [bob, carol] (Just policy)
        bobAgreement <- newPolicyAgreement bob [alice, carol] (Just policy)
        carolAgreement <- newPolicyAgreement carol [alice, bob] (Just otherPolicy)
        let delayedBob = do
              threadDelay 0.001
              runPolicyAgreement nullTracer bobSk "bob" bobAgreement store
        withAsyncLabelled ("alice", runPolicyAgreement nullTracer aliceSk "alice" aliceAgreement store) $ \_ ->
          withAsyncLabelled ("carol", runPolicyAgreement nullTracer carolSk "carol" carolAgreement store) $ \_ ->
            withAsyncLabelled ("bob", delayedBob) $ \_ -> do
              start <- getMonotonicTime
              result <- checkPolicyAgreement aliceAgreement
              end <- getMonotonicTime
              pure (diffTime end start, result)
      result `shouldBe` PolicyAgreementPending (Just policy) [] [(carol, Just otherPolicy)]
      elapsed `shouldBe` 0.001

    it "reports both missing and mismatched parties after the timeout" $ do
      (elapsed, result) <- shouldRunInSim $ do
        store <- newStore []
        aliceAgreement <- newPolicyAgreement alice [bob, carol] (Just policy)
        carolAgreement <- newPolicyAgreement carol [alice, bob] (Just otherPolicy)
        withAsyncLabelled ("alice", runPolicyAgreement nullTracer aliceSk "alice" aliceAgreement store) $ \_ ->
          withAsyncLabelled ("carol", runPolicyAgreement nullTracer carolSk "carol" carolAgreement store) $ \_ -> do
            start <- getMonotonicTime
            result <- checkPolicyAgreement aliceAgreement
            end <- getMonotonicTime
            pure (diffTime end start, result)
      result `shouldBe` PolicyAgreementPending (Just policy) [bob] [(carol, Just otherPolicy)]
      elapsed `shouldBe` 2

    forM_ [("once", True), ("repeatedly", False)] $ \(frequency, peerReplies) ->
      it ("retries once when a mirror overwrites the Init challenge " <> frequency) $ do
        (result, attempts) <- shouldRunInSim $ do
          let bobReply acks =
                let msg = PolicyAnnouncement "bob:0" Nothing acks
                 in Signed msg (sign bobSk msg) bob
              mirror = PolicyAnnouncement "mirror:0" Nothing mempty
          store <- newStore [bobReply mempty]
          agreement <- newPolicyAgreement alice [bob] Nothing
          writes <- newLabelledTVarIO "init-announcements" (0 :: Int)
          let overwrite signed@Signed{payload = PolicyAnnouncement{session}} = do
                publish store signed
                when (session == "alice:1") $ do
                  atomically $ modifyTVar' writes (+ 1)
                  attempt <- readTVarIO writes
                  if attempt == 2 && peerReplies
                    then publish store $ bobReply $ Map.singleton alice session
                    else publish store $ Signed mirror (sign aliceSk mirror) alice
          withAsyncLabelled ("alice", runPolicyAgreement nullTracer aliceSk "alice" agreement store{publish = overwrite}) $ \_ -> do
            status <- checkPolicyAgreement agreement
            (status,) <$> readTVarIO writes
        attempts `shouldBe` 2
        result `shouldBe` if peerReplies then PolicyAgreementReached Nothing else PolicyAgreementPending Nothing [bob] []

    it "retries a displaced Init challenge while Bob is missing despite Carol's mismatch" $ do
      (result, attempts) <- shouldRunInSim $ do
        let reply key peer peerSession fingerprint acks =
              let msg = PolicyAnnouncement peerSession fingerprint acks
               in Signed msg (sign key msg) peer
            bobReply = reply bobSk bob "bob:0" Nothing
            carolReply = reply carolSk carol "carol:0" (Just otherPolicy)
        -- Keep peer sessions stable so only the mirror can trigger a retry.
        store <- newStore [bobReply mempty, carolReply mempty]
        agreement <- newPolicyAgreement alice [bob, carol] Nothing
        writes <- newLabelledTVarIO "init-announcements" (0 :: Int)
        let onChallenge signed@Signed{payload = PolicyAnnouncement{session}} = do
              publish store signed
              when (session == "alice:1") $ do
                atomically $ modifyTVar' writes (+ 1)
                attempt <- readTVarIO writes
                let acknowledge = Map.singleton alice session
                case attempt of
                  1 -> publish store $ carolReply acknowledge
                  2 -> publish store $ bobReply acknowledge
                  _ -> pure ()
            overwriteAfterMismatch = do
              atomically $ do
                status <- readTVar $ agreementStatus agreement
                check $ status == PolicyAgreementPending Nothing [bob] [(carol, Just otherPolicy)]
              publish store $ reply aliceSk alice "mirror:0" Nothing mempty
        withAsyncLabelled ("alice", runPolicyAgreement nullTracer aliceSk "alice" agreement store{publish = onChallenge}) $ \_ ->
          withAsyncLabelled ("mirror", overwriteAfterMismatch) $ \_ -> do
            status <- checkPolicyAgreement agreement
            (status,) <$> readTVarIO writes
      attempts `shouldBe` 2
      result `shouldBe` PolicyAgreementPending Nothing [] [(carol, Just otherPolicy)]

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

    it "ignores stale agreement when Init refreshes the challenge during publication" $ do
      status <- shouldRunInSim $ do
        agreement <- newPolicyAgreement alice [bob] (Just policy)
        let store =
              PolicyStore
                { publish = const $ threadDelay 10
                , load = pure ([response bobSk bob policy "alice-new"], retry)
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
  (MonadAsync m, MonadLabelledSTM m) =>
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
      , load = do
          snapshot <- readTVarIO entries
          pure (Map.elems snapshot, readTVar entries >>= check . (/= snapshot))
      }

response :: Secret (SigningKey HydraKey) -> Party -> PolicyFingerprint -> Text -> Signed PolicyAnnouncement
response key party fingerprint challenge =
  let declaration = PolicyAnnouncement "peer-session" (Just fingerprint) (Map.singleton alice $ challenge <> ":0")
   in Signed declaration (sign key declaration) party

policy, otherPolicy :: PolicyFingerprint
policy = PolicyFingerprint $ Text.replicate 64 "a"
otherPolicy = PolicyFingerprint $ Text.replicate 64 "b"

unrestricted :: UserValidationRules
unrestricted = UserValidationRules Nothing AllowMinting Nothing Nothing Nothing Nothing Nothing Nothing

decodePolicy :: ByteString -> Either String UserValidationRules
decodePolicy bytes = first show (Yaml.decodeEither' bytes) >>= parseEither parsePolicyFile
