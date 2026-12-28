{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}

-- | Observe hydra transactions
module Hydra.Tx.Observe (
  module Hydra.Tx.Observe,
  module Hydra.Tx.Init,
  module Hydra.Tx.Decrement,
  module Hydra.Tx.Deposit,
  module Hydra.Tx.Increment,
  module Hydra.Tx.Recover,
  module Hydra.Tx.Close,
  module Hydra.Tx.Contest,
  module Hydra.Tx.Fanout,
) where

import Hydra.Cardano.Api
import Hydra.Prelude hiding (toList)

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Ledger.Api (IsPhase2Valid (..), isPhase2ValidTxL)
import Control.Lens ((^.))
import Data.Aeson (Value (Object, String), defaultOptions, genericToJSON, withObject, (.:))
import Data.Aeson qualified as Aeson (Value)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Lens (key, _Object, _String)
import Hydra.Contract.Head qualified as Head
import Hydra.Tx.Close (CloseObservation (..), observeCloseTx)
import Hydra.Tx.Contest (ContestObservation (..), observeContestTx)
import Hydra.Tx.Decrement (DecrementObservation (..), observeDecrementTx)
import Hydra.Tx.Deposit (DepositObservation (..), observeDepositTx)
import Hydra.Tx.Fanout (FanoutObservation (..), PartialFanoutObservation (..), observeFanoutTx, observeFinalPartialFanoutTx, observePartialFanoutTx)
import Hydra.Tx.Increment (IncrementObservation (..), observeIncrementTx)
import Hydra.Tx.Init (InitObservation (..), NotAnInitReason (..), isMalformedInit, observeInitTx)
import Hydra.Tx.Recover (RecoverObservation (..), observeRecoverTx)

-- * Observe Hydra Head transactions

-- | Generalised type for arbitrary Head observations on-chain.
data HeadObservation
  = NoHeadTx
  | Init InitObservation
  | Deposit DepositObservation
  | Recover RecoverObservation
  | Increment IncrementObservation
  | Decrement DecrementObservation
  | Close CloseObservation
  | Contest ContestObservation
  | PartialFanout PartialFanoutObservation
  | Fanout FanoutObservation
  | FinalPartialFanout FanoutObservation
  deriving stock (Eq, Show, Generic)

-- NOTE: Custom To/FromJSON instances to create a "flat" encoding. The default
-- generic implementation would use 'TaggedObject' with a "contents" field, but
-- we want it flat so it resembles what we (used to) have for 'OnChainTx'
-- without removing the sub-types.

instance ToJSON HeadObservation where
  toJSON = mergeContents . genericToJSON defaultOptions
   where
    mergeContents :: Aeson.Value -> Aeson.Value
    mergeContents v = do
      let tag = v ^. key "tag" . _String
      let km = v ^. key "contents" . _Object
      Object $ KeyMap.singleton "tag" (String tag) <> km

instance FromJSON HeadObservation where
  parseJSON = withObject "HeadObservation" $ \o -> do
    tag <- o .: "tag"
    case tag :: Text of
      "NoHeadTx" -> pure NoHeadTx
      "Init" -> Init <$> parseJSON (Object o)
      "Deposit" -> Deposit <$> parseJSON (Object o)
      "Recover" -> Recover <$> parseJSON (Object o)
      "Increment" -> Increment <$> parseJSON (Object o)
      "Decrement" -> Decrement <$> parseJSON (Object o)
      "Close" -> Close <$> parseJSON (Object o)
      "Contest" -> Contest <$> parseJSON (Object o)
      "PartialFanout" -> PartialFanout <$> parseJSON (Object o)
      "Fanout" -> Fanout <$> parseJSON (Object o)
      "FinalPartialFanout" -> FinalPartialFanout <$> parseJSON (Object o)
      _ -> fail $ "Unknown tag: " <> show tag

-- | Observe any Hydra head transaction.
observeHeadTx :: forall era. Exp.IsEra era => NetworkId -> Api.UTxO era -> Api.Tx era -> HeadObservation
observeHeadTx networkId utxo =
  fst . observeHeadTxWithReason networkId utxo

-- | Like 'observeHeadTx', but also reports why a transaction that really did
-- mint a head's tokens was rejected as an init (see 'isMalformedInit'). There is
-- nothing to act on in that case - hence the 'HeadObservation' is unaffected -
-- but it is worth logging, as the minting policy constrains none of the datum
-- fields involved.
observeHeadTxWithReason :: forall era. Exp.IsEra era => NetworkId -> Api.UTxO era -> Api.Tx era -> (HeadObservation, Maybe NotAnInitReason)
observeHeadTxWithReason networkId utxo tx
  -- NOTE: Never make an observation on invalid transactions.
  | not txIsValid = (NoHeadTx, Nothing)
  | otherwise =
      case observeInitTx tx of
        Right observation -> (Init observation, Nothing)
        Left reason ->
          ( fromMaybe NoHeadTx observeAnythingElse
          , if isMalformedInit reason then Just reason else Nothing
          )
 where
  -- XXX: This is throwing away valuable information! We should be collecting
  -- all "not an XX" reasons here in case we fall through and want that
  -- diagnostic information in the call site of this function. Collecting errors
  -- could be done with 'validation' or a similar package.
  --
  -- Every observer but the deposit one identifies its transaction by the
  -- redeemer spending a head or deposit output. The deposit observer matches on
  -- shape alone (a deposit output at index 0 with a consistent datum, in a
  -- transaction with an upper validity bound), which a head transaction can
  -- reproduce: a fanout distributes L2 outputs from index 0, and anyone can
  -- create a deposit-shaped output on L2. So it is tried last, and never for a
  -- transaction spending a head output, which no deposit does.
  observeAnythingElse =
    Increment <$> observeIncrementTx networkId utxo tx
      <|> Recover <$> observeRecoverTx networkId utxo tx
      <|> Decrement <$> observeDecrementTx utxo tx
      <|> Close <$> observeCloseTx utxo tx
      <|> Contest <$> observeContestTx utxo tx
      <|> PartialFanout <$> observePartialFanoutTx utxo tx
      <|> Fanout <$> observeFanoutTx utxo tx
      <|> FinalPartialFanout <$> observeFinalPartialFanoutTx utxo tx
      <|> Deposit <$> (guard (not spendsHeadOutput) *> observeDepositTx networkId tx)

  spendsHeadOutput = isJust $ findTxOutByScript (resolveInputsUTxO utxo tx) Head.validatorScript

  txIsValid = Exp.obtainCommonConstraints (Exp.useEra @era) $ toLedgerTx tx ^. isPhase2ValidTxL == Phase2Valid
