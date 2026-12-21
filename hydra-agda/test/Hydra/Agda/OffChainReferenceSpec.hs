-- | Pins each name the off-chain extraction surface exports to observable behaviour; see
-- "Hydra.Agda.ReferenceSpec" for why binding-level tests earn their place next to the differentials.
--
-- Two cases here also guard boundaries the oracle got wrong before: 'leaderRef' at @sn == 0@, where
-- the node's signed-'Int' arithmetic elects the LAST party and truncated ℕ subtraction would elect
-- the first, and 'depositStatusRef' with its two periods varied independently, which an oracle
-- taking a single period could not distinguish.
module Hydra.Agda.OffChainReferenceSpec where

import Control.Monad (forM_)
import Hydra.Agda.OffChainReference qualified as Agda
import Test.Hspec (Spec, describe, it, shouldBe)

import Hydra.Agda.OffChainReference (
  HsDepositStatus (..),
  HsPendingCommit (..),
  HsRecoverOutcome (..),
  HsReqDecOutcome (..),
  HsReqTxChange (..),
  HsReqTxEffect (..),
  HsReqTxOutcome (..),
  HsReqTxTerminal (..),
  HsSnapshotChange (..),
  HsSnapshotEffect (..),
  HsSnapshotOutcome (..),
  HsSnapshotPhase (..),
  HsSnapshotRejection (..),
  HsSnapshotWait (..),
  ackSnOutcomeRef,
  allSignedRef,
  contestEligibleRef,
  depositStatusRef,
  leaderRef,
  notAlreadySignedRef,
  recoverOutcomeRef,
  reqDecEligibleRef,
  reqDecOutcomeRef,
  reqSnDecommitOutputsRef,
  reqSnDecommitSettledRef,
  reqSnDepositDisjointRef,
  reqSnDepositSettledRef,
  reqSnNotBothRef,
  reqSnOutcomeRef,
  reqTxOutcomeRef,
  signEligibleRef,
 )

spec :: Spec
spec = do
  describe "lifecyclePhaseRef" $ do
    it "opens only Idle and preserves every other phase" $
      map (`Agda.lifecyclePhaseRef` Agda.Opened) [minBound .. maxBound]
        `shouldBe` [Agda.OpenHead, Agda.OpenHead, Agda.ClosedHead, Agda.FanoutProgress, Agda.FinalizedHead]
    it "keeps local fanout requests and their cancellation in Closed" $ do
      Agda.lifecyclePhaseRef Agda.ClosedHead Agda.FanoutStarted `shouldBe` Agda.ClosedHead
      Agda.lifecyclePhaseRef Agda.ClosedHead Agda.FanoutReverted `shouldBe` Agda.ClosedHead
      Agda.lifecyclePhaseRef Agda.FanoutProgress Agda.FanoutReverted `shouldBe` Agda.FanoutProgress
    it "enters partial fanout only after observing distribution" $ do
      Agda.lifecyclePhaseRef Agda.ClosedHead Agda.PartialObserved `shouldBe` Agda.FanoutProgress
    it "keeps contest in Closed" $
      Agda.lifecyclePhaseRef Agda.ClosedHead Agda.Contested `shouldBe` Agda.ClosedHead
    it "ends both fanout paths in Finalized" $ do
      Agda.lifecyclePhaseRef Agda.ClosedHead Agda.FannedOut `shouldBe` Agda.FinalizedHead
      Agda.lifecyclePhaseRef Agda.FanoutProgress Agda.FannedOut `shouldBe` Agda.FinalizedHead
    it "preserves Finalized for every retained event" $
      forM_ [minBound .. maxBound] $ \event ->
        Agda.lifecyclePhaseRef Agda.FinalizedHead event `shouldBe` Agda.FinalizedHead
  describe "chain clock observations" $ do
    it "retains the clock without an observation and replaces both fields with one" $ do
      let previous = Agda.ChainClock 105 1005
          observed = Agda.ChainClock 95 995
      Agda.chainClockRef previous Nothing `shouldBe` previous
      Agda.chainClockRef previous (Just observed) `shouldBe` observed
  describe "depositPolicyNoticeRef" $ do
    it "reports first and changed rejections but suppresses an unchanged retry" $ do
      Agda.depositPolicyNoticeRef Nothing 1 True `shouldBe` True
      Agda.depositPolicyNoticeRef (Just 1) 1 True `shouldBe` False
      Agda.depositPolicyNoticeRef (Just 1) 2 True `shouldBe` True
      Agda.depositPolicyNoticeRef (Just 1) 1 False `shouldBe` True
  describe "incremental workflow outcomes" $ do
    it "gives a selected commit priority over a pending decommit and ledger failure" $ do
      reqDecOutcomeRef True True False False 1 False 2 1 0 `shouldBe` ReqDecWaitCommit
      reqDecOutcomeRef False False True False 1 False 2 1 0 `shouldBe` ReqDecEmptyOutputs
      reqDecOutcomeRef False False True True 1 False 2 1 0 `shouldBe` ReqDecRequested
    it "checks registration and finalized ownership before the deadline" $ do
      forM_ [False, True] $ \deadlinePassed -> do
        forM_ [False, True] $ \blocked ->
          recoverOutcomeRef False blocked deadlinePassed `shouldBe` RecoveryMissing
        recoverOutcomeRef True True deadlinePassed `shouldBe` RecoveryBlocked
      recoverOutcomeRef True False False `shouldBe` RecoveryTooEarly
      recoverOutcomeRef True False True `shouldBe` RecoveryPosted
  -- created deadline T_deposit T_activate t
  describe "depositStatusRef" $ do
    let status = depositStatusRef 1_000 100_000
    it "is Inactive before the activation period has elapsed" $
      status 10_000 500 1_500 `shouldBe` InactiveS
    it "is Active once it has" $
      status 10_000 500 1_501 `shouldBe` ActiveS
    it "is Expired past deadline - T_deposit" $
      status 10_000 500 90_001 `shouldBe` ExpiredS
    it "follows T_activate independently of T_deposit" $
      -- Same instant, same expiry period, longer activation period: still Inactive.
      status 10_000 5_000 2_000 `shouldBe` InactiveS
    it "follows T_deposit independently of T_activate" $
      -- Same instant, same activation period, longer expiry period: already Expired.
      status 99_000 500 2_000 `shouldBe` ExpiredS
    it "prefers Expired over Active when both hold" $
      status 10_000 500 100_000 `shouldBe` ExpiredS

  -- v v̂ s ŝ leaderOk
  describe "signEligibleRef" $ do
    it "signs the next snapshot from the leader at the seen version" $
      signEligibleRef 1 1 5 4 True `shouldBe` True
    it "declines a snapshot number that skips one" $
      signEligibleRef 1 1 6 4 True `shouldBe` False
    it "declines a request from a non-leader" $
      signEligibleRef 1 1 5 4 False `shouldBe` False
    it "declines a version it has not seen" $
      signEligibleRef 2 1 5 4 True `shouldBe` False

  describe "reqDecEligibleRef" $ do
    it "starts a decommit when nothing is in flight" $
      reqDecEligibleRef NoCommitP False `shouldBe` True
    it "waits behind a pending commit" $
      reqDecEligibleRef CommitPendingP False `shouldBe` False
    it "waits behind a decommit in flight" $
      reqDecEligibleRef NoCommitP True `shouldBe` False
    -- The two commit states that must NOT hold a decommit back: an expired deposit is unclaimable
    -- and a recovered one is gone, and the node clears its recorded id on neither, so treating
    -- either as in flight blocks every later decommit on something no increment can settle.
    it "does not wait behind an expired commit" $
      reqDecEligibleRef CommitExpiredP False `shouldBe` True
    it "does not wait behind a commit that is already gone" $
      reqDecEligibleRef CommitGoneP False `shouldBe` True
    it "still waits behind a decommit whatever the commit state" $
      reqDecEligibleRef CommitExpiredP True `shouldBe` False

  describe "reqSnNotBothRef" $ do
    it "admits a commit alone" $ reqSnNotBothRef True False `shouldBe` True
    it "admits a decommit alone" $ reqSnNotBothRef False True `shouldBe` True
    it "admits neither" $ reqSnNotBothRef False False `shouldBe` True
    it "rejects both at once" $ reqSnNotBothRef True True `shouldBe` False

  describe "reqSnDecommitOutputsRef" $ do
    it "accepts a decommit that produces an output" $
      reqSnDecommitOutputsRef 1 `shouldBe` True
    it "rejects one that produces none" $
      reqSnDecommitOutputsRef 0 `shouldBe` False

  describe "reqSnDepositSettledRef" $ do
    it "settles the deposit bound into the confirmed snapshot" $
      reqSnDepositSettledRef True 7 7 `shouldBe` True
    it "rejects a look-alike deposit with matching content but another tx-id" $
      reqSnDepositSettledRef True 7 8 `shouldBe` False
    it "rejects when the content does not match either" $
      reqSnDepositSettledRef False 7 7 `shouldBe` False

  describe "reqSnDecommitSettledRef" $ do
    it "settles the decommit the confirmed snapshot carries" $
      reqSnDecommitSettledRef True True `shouldBe` True
    it "rejects a decommit with other outputs" $
      reqSnDecommitSettledRef True False `shouldBe` False
    it "rejects a request dropping the settling decommit" $
      reqSnDecommitSettledRef False False `shouldBe` False

  describe "reqSnDepositDisjointRef" $ do
    it "accepts a deposit whose outputs are all new to the head" $
      reqSnDepositDisjointRef [1, 2] [3] [4] `shouldBe` True
    it "accepts any deposit into an empty head without requested transactions" $
      reqSnDepositDisjointRef [] [] [1, 2] `shouldBe` True
    it "rejects a deposit re-using one output already in the head" $
      reqSnDepositDisjointRef [1, 2] [] [2, 3] `shouldBe` False
    it "rejects a deposit naming an output created by a requested transaction" $
      reqSnDepositDisjointRef [] [3] [3, 4] `shouldBe` False

  describe "notAlreadySignedRef" $ do
    it "accepts a party that has not signed this round" $
      notAlreadySignedRef [0, 1] 2 `shouldBe` True
    it "rejects a double signature" $
      notAlreadySignedRef [0, 1] 1 `shouldBe` False

  describe "allSignedRef" $ do
    it "confirms once every party has signed" $
      allSignedRef 3 [0, 1, 2] `shouldBe` True
    it "does not confirm while one is missing" $
      allSignedRef 3 [0, 1] `shouldBe` False
    it "ignores signatures from indices at or above n" $
      allSignedRef 2 [0, 1, 5] `shouldBe` True

  describe "contestEligibleRef" $ do
    it "contests with a newer confirmed snapshot" $
      contestEligibleRef 5 4 `shouldBe` True
    it "does not contest with an equal one" $
      contestEligibleRef 5 5 `shouldBe` False
    it "does not contest with an older one" $
      contestEligibleRef 4 5 `shouldBe` False

  -- m (where the head has suc m parties), sn, 0-based party index
  describe "leaderRef" $ do
    it "elects party (sn - 1) mod n for sn >= 1" $ do
      leaderRef 2 1 0 `shouldBe` True
      leaderRef 2 2 1 `shouldBe` True
      leaderRef 2 3 2 `shouldBe` True
      leaderRef 2 4 0 `shouldBe` True
    it "elects the LAST party at sn == 0, as the node's signed arithmetic does" $ do
      leaderRef 2 0 2 `shouldBe` True
      leaderRef 2 0 0 `shouldBe` False
    it "elects exactly one party in a single-party head" $
      leaderRef 0 7 0 `shouldBe` True

  describe "reqTxOutcomeRef" $ do
    it "retains receipt when an inapplicable transaction waits" $
      reqTxOutcomeRef False 1 False 2 1 0
        `shouldBe` HsReqTxOutcome ReqTxWaiting [ReqTxReceived] []
    it "finishes with an invalid transaction when its budget is exhausted" $
      reqTxOutcomeRef False 0 False 2 1 0
        `shouldBe` HsReqTxOutcome ReqTxFinished [ReqTxReceived, ReqTxInvalid] []
    it "applies before requesting a snapshot as the next leader" $
      reqTxOutcomeRef True 0 False 2 1 0
        `shouldBe` HsReqTxOutcome ReqTxFinished [ReqTxReceived, ReqTxApplied, ReqTxSnapshotDecided] [ReqTxRequestSnapshot]
    it "applies without proposing when another snapshot is in flight" $
      reqTxOutcomeRef True 1 True 2 1 0
        `shouldBe` HsReqTxOutcome ReqTxFinished [ReqTxReceived, ReqTxApplied] []
    it "applies without proposing as a follower" $
      reqTxOutcomeRef True 1 False 2 1 1
        `shouldBe` HsReqTxOutcome ReqTxFinished [ReqTxReceived, ReqTxApplied] []
    it "computes the next leader from snapshot number and party index" $
      reqTxOutcomeRef True 1 False 2 2 1
        `shouldBe` HsReqTxOutcome ReqTxFinished [ReqTxReceived, ReqTxApplied, ReqTxSnapshotDecided] [ReqTxRequestSnapshot]

  describe "snapshot outcome references" $ do
    it "distinguishes version and transaction waits" $ do
      reqSnOutcomeRef 0 0 0 1 1 2 0 1 True `shouldBe` SnapshotWaiting VersionMismatch
      reqSnOutcomeRef 0 0 0 0 1 2 0 1 True `shouldBe` SnapshotWaiting MissingTransactions
    it "retains partial signature ordering and discards rejected prefixes" $ do
      ackSnOutcomeRef CollectingSignatures 1 1 [] 0 2 True False 0 `shouldBe` SnapshotCompleted [RecordSignature] []
      ackSnOutcomeRef CollectingSignatures 1 1 [0, 1] 2 2 False True 1 `shouldBe` SnapshotRejected InvalidSignatureSet
    it "confirms and requests the next round as its leader" $
      ackSnOutcomeRef CollectingSignatures 1 1 [0, 1] 2 2 True True 1 `shouldBe` SnapshotCompleted [RecordSignature, ConfirmSnapshot, DecideNextSnapshot] [SendSnapshotRequest]
