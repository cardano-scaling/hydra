-- | Builders for fixtures whose output representation is known to be supported.
module Test.Hydra.Tx.Deposit (depositTx, mkDepositOutput) where

import Hydra.Cardano.Api
import Hydra.Prelude
import Hydra.Tx (CommitBlueprintTx, HeadId, headIdToPolicyId)
import Hydra.Tx.CommittedUTxO (parseCommittedUTxO)
import Hydra.Tx.Deposit qualified as Deposit

depositTx :: HasCallStack => NetworkId -> PParams LedgerEra -> HeadId -> CommitBlueprintTx Tx -> SlotNo -> UTCTime -> Maybe AddressInEra -> Tx
depositTx network pparams headId blueprint slot deadline address =
  either (error . ("Unsupported deposit fixture: " <>) . show) id $ Deposit.depositTx network pparams (fixturePolicy headId) blueprint slot (Deposit.DepositDeadline deadline) address

mkDepositOutput :: HasCallStack => NetworkId -> HeadId -> UTxO -> UTCTime -> TxOut ctx
mkDepositOutput network headId utxo deadline =
  either (error . ("Unsupported deposit fixture: " <>) . show) (\parsed -> Deposit.mkDepositOutput network (fixturePolicy headId) parsed (Deposit.DepositDeadline deadline)) (parseCommittedUTxO utxo)

fixturePolicy :: HasCallStack => HeadId -> PolicyId
fixturePolicy = fromMaybe (error "Invalid Cardano head id in fixture") . headIdToPolicyId
