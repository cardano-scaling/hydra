{-# LANGUAGE DuplicateRecordFields #-}

module Hydra.ChainObserver.NodeClient where

import Hydra.Prelude

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Credential qualified as Ledger
import Cardano.Ledger.Hashes qualified as LedgerHashes
import Control.Tracer.JSON (Tracer, traceWith)
import Data.Map.Strict qualified as Map
import Data.Version (Version)
import Hydra.Cardano.Api hiding (Block)
import Hydra.ChainObserver.VersionRegistry (KnownVersion (..))
import Hydra.Ledger.Cardano (BlockTransactions (..), adjustUTxO, compatibleUTxO, l1TxId, upgradeOutput)
import Hydra.Tx.HeadId (HeadId (..))
import Hydra.Tx.Observe (
  CloseObservation (..),
  ContestObservation (..),
  DecrementObservation (..),
  DepositObservation (..),
  FanoutObservation (..),
  HeadObservation (..),
  IncrementObservation (..),
  InitObservation (..),
  NotAnInitReason,
  PartialFanoutObservation (..),
  RecoverObservation (..),
  observeHeadTxWithReason,
 )

type ObserverHandler m = [(Maybe Version, ChainObservation)] -> m ()

data ChainObservation
  = ChainObservation
  { point :: ChainPoint
  , blockNo :: BlockNo
  , observed :: HeadObservation
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data NodeClient m = NodeClient
  { follow :: Maybe ChainPoint -> ObserverHandler m -> m ()
  , networkId :: NetworkId
  }

type ChainObserverLog :: Type
data ChainObserverLog
  = KnownVersions {knownVersions :: [Version]}
  | ConnectingToNode {nodeSocket :: SocketPath, networkId :: NetworkId}
  | ConnectingToExternalNode {networkId :: NetworkId}
  | StartObservingFrom {chainPoint :: ChainPoint}
  | HeadInitTx {headId :: HeadId}
  | HeadDepositTx {headId :: HeadId}
  | HeadRecoverTx {headId :: HeadId}
  | HeadIncrementTx {headId :: HeadId}
  | HeadDecrementTx {headId :: HeadId}
  | HeadCloseTx {headId :: HeadId}
  | HeadFanoutTx {headId :: HeadId}
  | HeadPartialFanoutTx {headId :: HeadId}
  | HeadAbortTx {headId :: HeadId}
  | HeadContestTx {headId :: HeadId}
  | Rollback {point :: ChainPoint}
  | RollForward {point :: ChainPoint, receivedTxIds :: [TxId]}
  | -- | A transaction minted a head's tokens but carries a datum that cannot be
    -- observed as an init. The head minting policy constrains none of the datum
    -- fields involved.
    HeadInitTxRejected {rejectedTxId :: TxId, notAnInitReason :: NotAnInitReason}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

logObservation :: HeadObservation -> Maybe ChainObserverLog
logObservation = \case
  NoHeadTx -> Nothing
  Init InitObservation{headId} -> Just HeadInitTx{headId}
  Deposit DepositObservation{headId} -> Just HeadDepositTx{headId}
  Recover RecoverObservation{headId} -> Just HeadRecoverTx{headId}
  Increment IncrementObservation{headId} -> Just HeadIncrementTx{headId}
  Decrement DecrementObservation{headId} -> Just HeadDecrementTx{headId}
  Close CloseObservation{headId} -> Just HeadCloseTx{headId}
  Contest ContestObservation{headId} -> Just HeadContestTx{headId}
  Fanout FanoutObservation{headId} -> Just HeadFanoutTx{headId}
  FinalPartialFanout FanoutObservation{headId} -> Just HeadFanoutTx{headId}
  PartialFanout PartialFanoutObservation{headId} -> Just HeadPartialFanoutTx{headId}

-- | Detect which known Hydra version's head validator script a transaction
-- touches, by checking outputs against known script hashes and inputs against
-- the tracked Hydra UTxO. Returns Nothing for non-Hydra transactions, acting
-- as a cheap pre-filter before the full observeHeadTx pipeline.
detectVersion :: [KnownVersion] -> Api.UTxO era -> Api.Tx era -> Maybe KnownVersion
detectVersion knownVersions utxo tx = find (txTouchesHydraScript utxo tx) knownVersions

txTouchesHydraScript :: forall era. Api.UTxO era -> Api.Tx era -> KnownVersion -> Bool
txTouchesHydraScript utxo tx KnownVersion{kvHeadScriptHash, kvDepositScriptHash} =
  any outputAtAnyHash (txOuts' tx)
    || any inputAtAnyHash (txIns' tx)
 where
  headSH = toShelleyScriptHash kvHeadScriptHash
  depositSH = toShelleyScriptHash <$> kvDepositScriptHash

  outputAtAnyHash :: Api.TxOut CtxTx era -> Bool
  outputAtAnyHash out =
    outputAtScriptHash headSH out
      || maybe False (`outputAtScriptHash` out) depositSH

  inputAtAnyHash :: TxIn -> Bool
  inputAtAnyHash txIn =
    inputAtAnyScriptHash headSH txIn
      || maybe False (`inputAtAnyScriptHash` txIn) depositSH

  inputAtAnyScriptHash :: LedgerHashes.ScriptHash -> TxIn -> Bool
  inputAtAnyScriptHash sh txIn =
    case Map.lookup txIn (UTxO.toMap utxo) of
      Nothing -> False
      Just out -> outputAtScriptHash sh out

outputAtScriptHash :: LedgerHashes.ScriptHash -> Api.TxOut ctx era -> Bool
outputAtScriptHash sh (Api.TxOut addr _ _ _) =
  case addr of
    Api.AddressInEra _ (Api.ShelleyAddress _ (Ledger.ScriptHashObj addrSH) _) -> sh == addrSH
    Api.AddressInEra _ (Api.ShelleyAddress _ (Ledger.KeyHashObj _) _) -> False
    Api.AddressInEra _ (Api.ByronAddress _) -> False

-- | Observe a transaction, additionally reporting why one that minted a head's
-- tokens could not be observed as an init (see 'isMalformedInit'). There is
-- nothing to report to an explorer in that case, but it is worth logging.
observeTx :: Exp.IsEra era => NetworkId -> Api.UTxO era -> Api.Tx era -> (Api.UTxO era, Maybe HeadObservation, Maybe NotAnInitReason)
observeTx networkId utxo tx =
  let utxo' = adjustUTxO tx utxo
      (observation, mNotAnInitReason) = observeHeadTxWithReason networkId utxo tx
   in case observation of
        NoHeadTx -> (utxo, Nothing, mNotAnInitReason)
        _ -> (utxo', Just observation, mNotAnInitReason)

-- | Like observeTx, but pre-filters via detectVersion. When detectVersion
-- returns Nothing, observeHeadTx is never called and the UTxO is unchanged.
observeTxVersioned ::
  Exp.IsEra era =>
  [KnownVersion] ->
  NetworkId ->
  Api.UTxO era ->
  Api.Tx era ->
  (Api.UTxO era, Maybe (Version, HeadObservation), Maybe NotAnInitReason)
observeTxVersioned knownVersions networkId utxo tx =
  case detectVersion knownVersions utxo tx of
    Nothing -> (utxo, Nothing, Nothing)
    Just kv ->
      let (utxo', mObs, mNotAnInitReason) = observeTx networkId utxo tx
       in (utxo', fmap (kvVersion kv,) mObs, mNotAnInitReason)

-- | What 'observeAll' saw in a sequence of transactions, in order.
data BlockObservations era = BlockObservations
  { adjustedUTxO :: !(Api.UTxO era)
  , observations :: ![(Version, HeadObservation)]
  , rejectedInits :: ![(TxId, NotAnInitReason)]
  -- ^ See 'observeTx'.
  }

observeAll :: forall era. Exp.IsEra era => [KnownVersion] -> NetworkId -> Api.UTxO era -> [Api.Tx era] -> BlockObservations era
observeAll knownVersions networkId utxo txs =
  let BlockObservations{adjustedUTxO, observations, rejectedInits} =
        foldl' go (BlockObservations utxo [] []) txs
   in BlockObservations
        { adjustedUTxO
        , observations = reverse observations
        , rejectedInits = reverse rejectedInits
        }
 where
  -- NOTE: The fields are strict because 'foldl'' only forces the accumulator
  -- to WHNF. Lazy ones would leave a thunk per transaction of the block,
  -- retaining its 'Tx' and the preceding UTxO snapshot.
  go :: BlockObservations era -> Api.Tx era -> BlockObservations era
  go BlockObservations{adjustedUTxO = utxo'', observations, rejectedInits} tx =
    let (utxo', mObs, mNotAnInitReason) = observeTxVersioned knownVersions networkId utxo'' tx
     in BlockObservations
          { adjustedUTxO = utxo'
          , observations = maybe observations (: observations) mObs
          , rejectedInits = maybe rejectedInits (\reason -> (l1TxId tx, reason) : rejectedInits) mNotAnInitReason
          }

-- | The observer owns its UTxO in memory. It can keep Dijkstra outputs
-- intact, including reference scripts that do not fit in the Head ledger.
data ObserverState
  = ObservingConway !UTxO
  | ObservingDijkstra !(Api.UTxO Api.DijkstraEra)

initialObserverState :: ObserverState
initialObserverState = ObservingConway mempty

-- | Both transports report the same events and advance the same UTxO.
observeBlock ::
  forall m.
  Monad m =>
  Tracer m ChainObserverLog ->
  [KnownVersion] ->
  NetworkId ->
  ObserverHandler m ->
  ChainPoint ->
  BlockNo ->
  ObserverState ->
  BlockTransactions ->
  m ObserverState
observeBlock tracer versions networkId observerHandler point height current = \case
  NoTransactions -> report [] [] [] >> pure current
  ConwayTransactions txs -> ObservingConway <$> process conway txs
  DijkstraTransactions txs -> ObservingDijkstra <$> process dijkstra txs
 where
  -- Chain sync can return to Conway after a rollback. Keep only outputs
  -- representable in Conway, without changing their L1 references.
  conway = case current of
    ObservingConway outputs -> outputs
    ObservingDijkstra outputs -> compatibleUTxO outputs

  dijkstra = case current of
    ObservingConway outputs -> forceUTxO $ UTxO.UTxO $ Map.map upgradeOutput $ UTxO.unUTxO outputs
    ObservingDijkstra outputs -> outputs

  process :: Exp.IsEra era => Api.UTxO era -> [Api.Tx era] -> m (Api.UTxO era)
  process utxo txs = do
    let BlockObservations{adjustedUTxO, observations, rejectedInits} = observeAll versions networkId utxo txs
    report (map l1TxId txs) observations rejectedInits
    pure adjustedUTxO

  report :: [TxId] -> [(Version, HeadObservation)] -> [(TxId, NotAnInitReason)] -> m ()
  report receivedTxIds observations rejectedInits = do
    traceWith tracer RollForward{point, receivedTxIds}
    mapM_ (traceWith tracer) $ mapMaybe (logObservation . snd) observations
    forM_ rejectedInits $ \(rejectedTxId, notAnInitReason) ->
      traceWith tracer HeadInitTxRejected{rejectedTxId, notAnInitReason}
    observerHandler $ case observations of
      [] -> [(Nothing, ChainObservation point height NoHeadTx)]
      _ : _ -> [(Just v, ChainObservation point height obs) | (v, obs) <- observations]
