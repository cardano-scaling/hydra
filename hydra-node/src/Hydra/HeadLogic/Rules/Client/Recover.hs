{-# LANGUAGE OverloadedRecordDot #-}

module Hydra.HeadLogic.Rules.Client.Recover (handleRecover) where

import Data.Map.Strict qualified as Map (lookup)
import Hydra.API.ClientMessage (ClientMessage (RejectRecoverBeforeDeadline))
import Hydra.Chain (PostChainTx (..))
import Hydra.HeadLogic.Error (
  LogicError (..),
  RequirementFailure (..),
 )
import Hydra.HeadLogic.Outcome (Effect (..))
import Hydra.HeadLogic.Program (
  Program,
  emit,
  reject,
  traceB,
 )
import Hydra.Node.State (ChainPointTime (..), Deposit (..), PendingDeposits)
import Hydra.Prelude hiding (State, state)
import Hydra.Tx (IsTx, TxIdType)

-- | Request a recovery after the deadline unless a retained finalized
-- increment claims the deposit.
handleRecover ::
  IsTx tx =>
  ChainPointTime ->
  PendingDeposits tx ->
  Maybe (TxIdType tx) ->
  TxIdType tx ->
  Program tx ()
handleRecover chainTime pendingDeposits finalizedDeposit recoverTxId = do
  let found = Map.lookup recoverTxId pendingDeposits

  void $ traceB "deposit is registered" (isJust found)

  deposit <- case found of
    Nothing -> reject $ RequireFailed NoMatchingDeposit
    Just deposit -> do
      unclaimed <-
        traceB
          "deposit is not claimed by a finalized increment"
          (finalizedDeposit /= Just recoverTxId)

      unless unclaimed $
        reject $
          RequireFailed RecoverBlockedByFinalizedCommit{depositTxId = recoverTxId}

      pure deposit

  let Deposit{headId, deposited, deadline = depositDeadline} = deposit

  deadlineNotReached <-
    traceB
      "deposit deadline is not yet reached"
      (chainTime.currentChainTime <= depositDeadline)

  if deadlineNotReached
    then emit $ ClientEffect $ RejectRecoverBeforeDeadline recoverTxId depositDeadline
    else
      emit
        OnChainEffect
          { postChainTx =
              RecoverTx
                { headId
                , recoverTxId
                , deadline = chainTime.currentSlot
                , recoverUTxO = deposited
                }
          }
