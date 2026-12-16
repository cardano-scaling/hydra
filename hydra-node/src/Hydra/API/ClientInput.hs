module Hydra.API.ClientInput where

import Hydra.HeadLogic.Cardano (cardanoSnapshotLimits)
import Hydra.HeadLogic.Limits (SnapshotLimits, checkOutputCount)
import Hydra.Prelude

import Hydra.Tx (ConfirmedSnapshot (..), IsTx (..), Snapshot (..), TxIdType, combinedUTxO, getSnapshot)
import Hydra.Tx.Accumulator (AccumulatorTooLarge)
import Hydra.Tx.Snapshot.Admission (SnapshotAdmissionError, admitSnapshot)

data ClientInput tx
  = Init
  | NewTx {transaction :: tx}
  | Recover {recoverTxId :: TxIdType tx}
  | Decommit {decommitTx :: tx}
  | Close
  | SafeClose
  | Contest
  | Fanout
  | -- | Fan out a user-selected subset of the closed head's UTxO. Unlike
    -- 'Fanout' (which drains the whole set automatically), this distributes only
    -- 'utxoToFanout' and then waits for the next 'PartialFanout' command. Once a
    -- partial fanout has started, 'Fanout' is no longer accepted; the user keeps
    -- issuing 'PartialFanout' until the head is drained, at which point the node
    -- automatically produces the final fanout that burns the head tokens.
    PartialFanout {utxoToFanout :: UTxOType tx}
  | SideLoadSnapshot {snapshot :: ConfirmedSnapshot tx}
  deriving stock (Generic)

deriving stock instance IsTx tx => Eq (ClientInput tx)
deriving stock instance IsTx tx => Show (ClientInput tx)
deriving anyclass instance IsTx tx => ToJSON (ClientInput tx)
deriving anyclass instance IsTx tx => FromJSON (ClientInput tx)

instance IsTx tx => ToCBOR (ClientInput tx) where
  toCBOR = genericToCBOR

instance IsTx tx => FromCBOR (ClientInput tx) where
  fromCBOR = genericFromCBOR

-- | Check live input and rebuild its snapshot caches before logging or queueing.
parseClientInput :: IsTx tx => ClientInput tx -> Either SnapshotAdmissionError (ClientInput tx)
parseClientInput input = case input of
  SideLoadSnapshot (ConfirmedSnapshot snapshot signatures) -> do
    admitted <- admitSnapshot snapshot
    pure $ SideLoadSnapshot $ ConfirmedSnapshot admitted signatures
  SideLoadSnapshot InitialSnapshot{} -> Right input
  Init -> Right input
  NewTx{} -> Right input
  Recover{} -> Right input
  Decommit{} -> Right input
  Close -> Right input
  SafeClose -> Right input
  Contest -> Right input
  Fanout -> Right input
  PartialFanout{} -> Right input

-- | A contextual capacity policy for the core. Physical capacity and pending
-- action shape are parsed independently at the API boundary.
validateClientInput :: IsTx tx => ClientInput tx -> Either AccumulatorTooLarge (ClientInput tx)
validateClientInput = validateClientInputWith cardanoSnapshotLimits

validateClientInputWith :: forall tx. IsTx tx => SnapshotLimits -> ClientInput tx -> Either AccumulatorTooLarge (ClientInput tx)
validateClientInputWith limits = \case
  input@SideLoadSnapshot{snapshot} ->
    let Snapshot{utxo, utxoToCommit, utxoToDecommit} = getSnapshot snapshot
     in input
          <$ traverse_
            (checkOutputCount limits . length . outputsOfUTxO @tx)
            [combinedUTxO utxo Nothing utxoToDecommit, combinedUTxO utxo utxoToCommit Nothing]
  input -> Right input
