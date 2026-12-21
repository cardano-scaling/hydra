module Hydra.Network.Policy (module Hydra.Network.Policy, PolicyFingerprint (..)) where

import Hydra.Prelude

import Cardano.Binary (serialize')
import Cardano.Crypto.Hash (Blake2b_256, hashToStringAsHex, hashWithSerialiser)
import Cardano.Crypto.Util (SignableRepresentation (..))
import Codec.CBOR.Decoding (TokenType (TypeNull), decodeNull, peekTokenType)
import Codec.CBOR.Encoding (Encoding, encodeNull)
import Control.Concurrent.Class.MonadSTM (check, modifyTVar', orElse, readTVarIO, writeTVar)
import Control.Tracer (Tracer, traceWith)
import Data.Map.Strict qualified as Map
import Data.Secret (Secret)
import Data.Set qualified as Set
import Hydra.Network.Authenticate (Signed (..))
import Hydra.Tx (Party (..), deriveParty)
import Hydra.Tx.Crypto (HydraKey, SigningKey, sign, verify)
import Hydra.UserValidation (PolicyFingerprint (..))
import Hydra.UserValidationRules (MintingOnL2Rule (..), PolicyRule (..), UserValidationRules (..))

data PolicyAnnouncement = PolicyAnnouncement
  { session :: Text
  , fingerprint :: Maybe PolicyFingerprint
  , acknowledgements :: Map Party Text
  }
  deriving stock (Eq, Show, Generic)

instance ToCBOR PolicyAnnouncement where
  -- Keep configured-policy messages unchanged so existing signatures still verify.
  -- Null means that this participant has no policy.
  toCBOR PolicyAnnouncement{session, fingerprint, acknowledgements} =
    toCBOR ("PolicyAnnouncement" :: Text)
      <> toCBOR session
      <> maybe encodeNull toCBOR fingerprint
      <> toCBOR acknowledgements

instance FromCBOR PolicyAnnouncement where
  fromCBOR = do
    tag <- fromCBOR
    unless (tag == ("PolicyAnnouncement" :: Text)) $
      fail $
        show tag <> " is not a proper CBOR-encoded PolicyAnnouncement"
    session <- fromCBOR
    fingerprint <-
      peekTokenType >>= \case
        TypeNull -> Nothing <$ decodeNull
        _ -> Just <$> fromCBOR
    acknowledgements <- fromCBOR
    pure PolicyAnnouncement{session, fingerprint, acknowledgements}

instance SignableRepresentation PolicyAnnouncement where
  getSignableRepresentation = serialize'

data PolicyStore m = PolicyStore
  { publish :: Signed PolicyAnnouncement -> m ()
  , load :: m ([Signed PolicyAnnouncement], STM m ())
  -- ^ Read the latest declarations and wait for the next change in STM.
  }

data PolicyLog
  = PolicyAgreementReached (Maybe PolicyFingerprint)
  | PolicyAgreementPending
      { ourPolicy :: Maybe PolicyFingerprint
      , missingParties :: [Party]
      , mismatchedPolicies :: [(Party, Maybe PolicyFingerprint)]
      }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

-- | Track whether participants use the same policy settings.
-- Every Init asks for new replies so an old agreement cannot approve it.
-- This tracks agreement, not Init commands.
data PolicyAgreement m = PolicyAgreement
  { expectedParties :: Set Party
  , configuredPolicy :: Maybe PolicyFingerprint
  , agreementRound :: TVar m Natural
  , agreementStatus :: TVar m PolicyLog
  }

newPolicyAgreement :: MonadLabelledSTM m => Party -> [Party] -> Maybe PolicyFingerprint -> m (PolicyAgreement m)
newPolicyAgreement me parties configuredPolicy = do
  let expectedParties = Set.delete me $ Set.fromList parties
  agreementRound <- newLabelledTVarIO "policy-agreement-round" 0
  agreementStatus <- newLabelledTVarIO "policy-agreement-status" $ initialAgreement expectedParties configuredPolicy
  pure PolicyAgreement{expectedParties, configuredPolicy, agreementRound, agreementStatus}

initialAgreement :: Set Party -> Maybe PolicyFingerprint -> PolicyLog
initialAgreement parties policy
  | Set.null parties = PolicyAgreementReached policy
  | otherwise = PolicyAgreementPending policy (Set.toList parties) []

refreshAgreement :: MonadSTM m => PolicyAgreement m -> STM m ()
refreshAgreement PolicyAgreement{expectedParties, configuredPolicy, agreementRound, agreementStatus} = do
  modifyTVar' agreementRound (+ 1)
  writeTVar agreementStatus $ initialAgreement expectedParties configuredPolicy

-- | Allow one local etcd reconnect interval and time for the signed exchange.
policyAgreementTimeout :: DiffTime
policyAgreementTimeout = 2

-- | Ask participants to confirm their settings for this Init.
-- Finish as soon as all peers reply or 'policyAgreementTimeout' expires.
-- The caller rejects failed checks instead of saving Init for later.
checkPolicyAgreement :: (MonadAsync m, MonadDelay m) => PolicyAgreement m -> m PolicyLog
checkPolicyAgreement agreement@PolicyAgreement{agreementStatus} = do
  atomically $ refreshAgreement agreement
  either id id
    <$> raceLabelled
      ("policy-check-timeout", threadDelay policyAgreementTimeout >> readTVarIO agreementStatus)
      ( "policy-check"
      , atomically $ do
          status <- readTVar agreementStatus
          case status of
            PolicyAgreementReached{} -> pure status
            PolicyAgreementPending{missingParties} -> status <$ check (null missingParties)
      )

policyFingerprint :: UserValidationRules -> PolicyFingerprint
policyFingerprint =
  PolicyFingerprint . toText . hashToStringAsHex . hashWithSerialiser @Blake2b_256 encode
 where
  -- Fixed field order and sorted sets make this independent of YAML formatting.
  -- Change the domain version if the encoding or interpretation changes.
  encode :: UserValidationRules -> Encoding
  encode UserValidationRules{policyRule, l2MintingRule, maxUTxOCount, maxOutputValueAssets, maxDatumSize, allowedScriptAddresses, allowedDeposits, allowedDepositSigners} =
    toCBOR (if isNothing allowedDepositSigners then "hydra-policy-v2" else "hydra-policy-v3" :: Text)
      <> toCBOR allowedPolicies
      <> toCBOR (l2MintingRule == ForbidMinting)
      <> toCBOR maxUTxOCount
      <> toCBOR maxOutputValueAssets
      <> toCBOR maxDatumSize
      <> toCBOR (Set.toAscList <$> allowedScriptAddresses)
      <> toCBOR (Set.toAscList <$> allowedDeposits)
      <> foldMap (toCBOR . Set.toAscList) allowedDepositSigners
   where
    allowedPolicies = case policyRule of
      Nothing -> Nothing
      Just ForbidAnyPolicy -> Just []
      Just (AllowOnlyPolicies policies) -> Just $ Set.toAscList policies

-- | Exchange policy settings while the node keeps running.
-- Publish a new request when Init asks for a check. Keep answering peers
-- even when this node has no Init request.
runPolicyAgreement ::
  MonadSTM m =>
  Tracer m PolicyLog ->
  Secret (SigningKey HydraKey) ->
  Text ->
  PolicyAgreement m ->
  PolicyStore m ->
  m ()
runPolicyAgreement tracer signingKey session PolicyAgreement{expectedParties, configuredPolicy, agreementRound, agreementStatus} PolicyStore{publish, load} = do
  initial <- readTVarIO agreementStatus
  traceWith tracer initial
  monitor Nothing Map.empty initial False
 where
  me = deriveParty signingKey
  challenge roundNumber = session <> ":" <> show roundNumber

  announce roundNumber acknowledgements = do
    let declaration = PolicyAnnouncement (challenge roundNumber) configuredPolicy acknowledgements
    publish $ Signed declaration (sign signingKey declaration) me

  monitor previousRound previousAcknowledgements previousStatus canRetry = do
    (declarations, waitForChange) <- load
    roundNumber <- readTVarIO agreementRound
    let newRound = previousRound /= Just roundNumber
        peers =
          Map.fromList
            [ (party, declaration)
            | Signed declaration signature party@Party{vkey} <- declarations
            , party `Set.member` expectedParties
            , verify vkey signature declaration
            ]
        acknowledgements = Map.map (\PolicyAnnouncement{session = peerSession} -> peerSession) peers
        fresh = Map.filter (\PolicyAnnouncement{acknowledgements = acks} -> Map.lookup me acks == Just (challenge roundNumber)) peers
        missing = Set.toList $ expectedParties Set.\\ Map.keysSet fresh
        mismatched = [(party, peerPolicy) | (party, PolicyAnnouncement{fingerprint = peerPolicy}) <- Map.toList fresh, peerPolicy /= configuredPolicy]
        status = case (missing, mismatched) of
          ([], []) -> PolicyAgreementReached configuredPolicy
          _ -> PolicyAgreementPending configuredPolicy missing mismatched
        -- Mirrors share one key. Restore a displaced challenge once so that
        -- two simultaneous requests cannot keep overwriting each other.
        pending = not (null missing)
        retryAvailable = pending && (if newRound then roundNumber > 0 else canRetry)
        displaced = not newRound && any (isOtherSession roundNumber) declarations
        retryChallenge = retryAvailable && displaced
    when (newRound || retryChallenge || acknowledgements /= previousAcknowledgements) $
      announce roundNumber acknowledgements
    -- Another Init may start while etcd is still responding.
    -- Ignore this result if it belongs to an earlier check.
    accepted <- atomically $ do
      currentRound <- readTVar agreementRound
      if currentRound /= roundNumber
        then pure False
        else True <$ writeTVar agreementStatus status
    when (accepted && status /= previousStatus) $ traceWith tracer status
    atomically $
      waitForChange `orElse` (readTVar agreementRound >>= check . (/= roundNumber))
    monitor (Just roundNumber) acknowledgements (if accepted then status else previousStatus) (retryAvailable && not displaced)

  isOtherSession roundNumber (Signed PolicyAnnouncement{session = other} _ party) =
    party == me && other /= challenge roundNumber
