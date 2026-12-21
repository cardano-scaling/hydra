---
title: Head logic machines
sidebar_position: 4
---

This page is generated from the Haskell machine signatures. The overview diagrams show state ownership; arrows in the individual machine diagrams show permitted phase transitions.

A validation workflow returns a typed result to its caller for the current input; these results are not persisted state.

## Node state updates

The node owns the Head state, deposit registry, and observed chain time and synchronisation status. Deposits remain recoverable after their Head closes. Tick inputs trigger time-dependent work in the rules.

Updates: [`Hydra.HeadLogic.State.Node.step`](../../../../hydra-node/src/Hydra/HeadLogic/State/Node.hs#L54).

| Machine | Topology |
| --- | --- |
| [`Hydra.HeadLogic.State.Head.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Head.hs#L160) | [`Hydra.HeadLogic.State.Head.LifecycleTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Head.hs#L107) |
| [`Hydra.HeadLogic.State.Deposits.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Deposits.hs#L35) | [`Crem.Topology.TrivialTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Deposits.hs#L35) (in the machine signature) |

```mermaid
flowchart TD
  node["Node state"] --> head["Head lifecycle"]
  node --> deposits["Deposit registry"]
  node --> clock["Chain time and synchronisation"]
  head -->|when Open| coordinated["Off-chain state"]

```


The node applies each state-change event to the relevant components and updates chain time and synchronisation directly in NodeState. Increment settlement reads the deposited UTxO before the registry marks it consumed and passes that value to the Head.

## Off-chain state updates

An open Head owns snapshots, local transactions and decommit reservations, and commit selection. Ordinary transaction commands go directly to the transaction machine.

Updates: [`Hydra.HeadLogic.State.Coordinated.advance`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated.hs#L166).

| Machine | Topology |
| --- | --- |
| [`Hydra.HeadLogic.State.Coordinated.Snapshots.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Snapshots.hs#L88) | [`Hydra.HeadLogic.State.Coordinated.Snapshots.Topology.SnapshotTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Snapshots/Topology.hs#L28) |
| [`Hydra.HeadLogic.State.Coordinated.Transactions.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Transactions.hs#L130) | [`Hydra.HeadLogic.State.Coordinated.Transactions.DecommitTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Transactions.hs#L82) |
| [`Hydra.HeadLogic.State.Coordinated.Commits.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Commits.hs#L54) | [`Crem.Topology.TrivialTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Commits.hs#L54) (in the machine signature) |

```mermaid
flowchart TD
  coordinated["Off-chain state"] --> snapshots["Snapshots"]
  coordinated --> transactions["Local transactions and decommit"]
  coordinated --> commits["Commit selection"]

```


Snapshot acceptance, confirmation and adoption update the snapshot first, reconcile local transactions and decommit reservations, then update commit selection. Settlement uses the same order. Retained events restore snapshot state without repeating live admission checks.

## Head lifecycle

This is the lifecycle of the Head protocol.

- Machine: [`Hydra.HeadLogic.State.Head.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Head.hs#L160).
- Topology: [`Hydra.HeadLogic.State.Head.LifecycleTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Head.hs#L107).

↻ marks a transition that keeps the same state.

```mermaid
stateDiagram-v2
state "Idle" as s0
state "Open" as s1
state "Closed" as s2
state "PartialFanout" as s3
state "Finalized" as s4
s1 : ↻ Increment / Decrement
s2 : ↻ Contest
s3 : ↻ PartialFanout
s0 --> s1 : Init
s1 --> s2 : Close
s2 --> s3 : PartialFanout
s2 --> s4 : Fanout
s3 --> s4 : FinalPartialFanout

```

## All inputs into the head logic

Client commands, network messages, and chain events.

- Machine: [`Hydra.HeadLogic.Rules.Input.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Input.hs#L111).
- Topology: [`Hydra.HeadLogic.Rules.Input.InputTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Input.hs#L68).

```mermaid
stateDiagram-v2
state "CheckInputSize" as s0
state "CheckSynchronisation" as s1
state "HandleIdle" as s2
state "HandleOpen" as s3
state "HandleClosed" as s4
state "HandleFanout" as s5
state "HandleFinalized" as s6
state "Finished" as s7
s0 --> s1
s1 --> s2
s1 --> s3
s1 --> s4
s1 --> s5
s1 --> s6
s1 --> s7
s2 --> s7
s3 --> s7
s4 --> s7
s5 --> s7
s6 --> s7

```

## ReqTx: Receive a transaction

Check duplicates, outputs and deposits before selecting a snapshot or deciding whether to retry.

- Machine: [`Hydra.HeadLogic.Rules.Network.ReqTx.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/ReqTx.hs#L137).
- Topology: [`Hydra.HeadLogic.Rules.Network.ReqTx.ReqTxTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/ReqTx.hs#L97).

```mermaid
stateDiagram-v2
state "CheckDuplicate" as s0
state "CheckOutputs" as s1
state "CheckDeposits" as s2
state "SelectSnapshot" as s3
state "RetryOrInvalidate" as s4
state "Finished" as s5
s0 --> s1
s0 --> s5
s1 --> s2
s1 --> s4
s2 --> s3
s2 --> s4
s3 --> s5
s4 --> s5

```

## ReqDec: Receive a decommit request

Check competing incremental work and transaction validity before recording a pending decommit.

- Machine: [`Hydra.HeadLogic.Rules.Network.ReqDec.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/ReqDec.hs#L112).
- Topology: [`Hydra.HeadLogic.Rules.Network.ReqDec.ReqDecTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/ReqDec.hs#L78).

```mermaid
stateDiagram-v2
state "CheckCommit" as s0
state "ValidateDecommit" as s1
state "RecordAndRequest" as s2
state "Finished" as s3
s0 --> s1
s0 --> s3
s1 --> s2
s1 --> s3
s2 --> s3

```

## ReqSn: Receive a snapshot request

The `ValidateRequest` stage runs `validationWorkflow` to check the request, resolve incremental work, apply transactions and check commitment capacity. The remaining stages sign and acknowledge the snapshot, prune local transactions and retain the snapshot.

- Machine: [`Hydra.HeadLogic.Rules.Network.ReqSn.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/ReqSn.hs#L332).
- Topology: [`Hydra.HeadLogic.Rules.Network.ReqSn.ReqSnTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/ReqSn.hs#L307).
- Includes: [`Hydra.HeadLogic.Rules.Network.ReqSn.validationWorkflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/ReqSn.hs#L174).

```mermaid
stateDiagram-v2
state "ValidateRequest" as s0
state "SignAndAcknowledge" as s1
state "PruneLocalTransactions" as s2
state "Finished" as s3
s0 --> s1
s1 --> s2
s2 --> s3

```

## AckSn: Receive a snapshot acknowledgement

Collect a signature for the owned candidate; a complete certificate permits confirmation and continuation.

- Machine: [`Hydra.HeadLogic.Rules.Network.AckSn.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/AckSn.hs#L186).
- Topology: [`Hydra.HeadLogic.Rules.Network.AckSn.AckTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Network/AckSn.hs#L127).

```mermaid
stateDiagram-v2
state "CheckNumber" as s0
state "FindSnapshot" as s1
state "CollectSignature" as s2
state "CheckComplete" as s3
state "ConfirmSnapshot" as s4
state "PublishIncrementalEffects" as s5
state "RequestNext" as s6
state "Finished" as s7
s0 --> s1
s1 --> s2
s1 --> s7
s2 --> s3
s3 --> s4
s3 --> s7
s4 --> s5
s5 --> s6
s6 --> s7

```

## Decommit rules

Check availability, ledger applicability, nonempty outputs and capacity.

- Machine: [`Hydra.HeadLogic.Rules.Decommit.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Decommit.hs#L83).
- Topology: [`Hydra.HeadLogic.Rules.Decommit.DecommitTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Decommit.hs#L41).

```mermaid
stateDiagram-v2
state "CheckPending" as s0
state "ApplyLedger" as s1
state "CheckOutputs" as s2
state "CheckCapacity" as s3
state "Accepted" as s4
state "Refused" as s5
s0 --> s1
s0 --> s5
s1 --> s2
s1 --> s5
s2 --> s3
s2 --> s5
s3 --> s4
s3 --> s5

```

## Deposit admission

Check deposit ID and signer policy, candidate UTxO policy and capacity before selecting a deposit.

- Machine: [`Hydra.HeadLogic.Rules.Deposit.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Deposit.hs#L55).
- Topology: [`Hydra.HeadLogic.Rules.Deposit.DepositTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Deposit.hs#L28).

```mermaid
stateDiagram-v2
state "CheckDepositPolicy" as s0
state "CheckCandidateUTxO" as s1
state "CheckCapacity" as s2
state "Accepted" as s3
state "Skipped" as s4
s0 --> s1
s0 --> s4
s1 --> s2
s1 --> s4
s2 --> s3
s2 --> s4

```

## Snapshot user policy

Check deposit ID and signer policy, decommit transaction rules, ordinary transactions and the combined UTxO before proposing or signing.

- Machine: [`Hydra.HeadLogic.Rules.SnapshotPolicy.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/SnapshotPolicy.hs#L75).
- Topology: [`Hydra.HeadLogic.Rules.SnapshotPolicy.SnapshotPolicyTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/SnapshotPolicy.hs#L34).

```mermaid
stateDiagram-v2
state "CheckDepositPolicy" as s0
state "CheckDecommitTransaction" as s1
state "CheckTransactionsAndUTxO" as s2
state "Accepted" as s3
state "Rejected" as s4
s0 --> s1
s0 --> s4
s1 --> s2
s1 --> s4
s2 --> s3
s2 --> s4

```

## Client decommit

Validate a client decommit before broadcasting it.

- Machine: [`Hydra.HeadLogic.Rules.Client.Decommit.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Client/Decommit.hs#L69).
- Topology: [`Hydra.HeadLogic.Rules.Client.Decommit.DecommitTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Client/Decommit.hs#L40).

```mermaid
stateDiagram-v2
state "ValidateDecommit" as s0
state "Broadcast" as s1
state "Finished" as s2
s0 --> s1
s0 --> s2
s1 --> s2

```

## Client fanout

Validate a selection, retain its matching intent and post the planned transaction.

- Machine: [`Hydra.HeadLogic.Rules.Client.Fanout.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Client/Fanout.hs#L54).
- Topology: [`Hydra.HeadLogic.Rules.Client.Fanout.FanoutTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Client/Fanout.hs#L29).

```mermaid
stateDiagram-v2
state "ValidateSelection" as s0
state "RecordIntent" as s1
state "PostStep" as s2
state "Finished" as s3
s0 --> s1
s0 --> s3
s1 --> s2
s2 --> s3

```

## Side-load a snapshot

Check compatibility, verify a signed snapshot, adopt and clear local work.

- Machine: [`Hydra.HeadLogic.Rules.Client.SideLoad.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Client/SideLoad.hs#L90).
- Topology: [`Hydra.HeadLogic.Rules.Client.SideLoad.SideLoadTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Client/SideLoad.hs#L59).

```mermaid
stateDiagram-v2
state "CheckCompatibility" as s0
state "VerifyCertificate" as s1
state "AdoptSnapshot" as s2
state "ClearLocalState" as s3
state "ReportRefusal" as s4
state "Finished" as s5
s0 --> s1
s0 --> s3
s0 --> s4
s1 --> s2
s1 --> s4
s2 --> s3
s3 --> s5
s4 --> s5

```

## Observe close or contest

Attempt adoption, record the observed chain fact even when verification fails, then consider contesting with a newer certificate.

- Machine: [`Hydra.HeadLogic.Rules.Chain.Lifecycle.maybeContestWorkflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Chain/Lifecycle.hs#L199).
- Topology: [`Hydra.HeadLogic.Rules.Chain.Lifecycle.ObservationTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Chain/Lifecycle.hs#L80).

```mermaid
stateDiagram-v2
state "AdoptCandidate" as s0
state "RecordObservation" as s1
state "ContestNewer" as s2
state "Finished" as s3
s0 --> s1
s1 --> s2
s2 --> s3

```

## Observe incremental settlement

Record the chain observation, reconcile a matching candidate and consider requesting the next snapshot.

- Machine: [`Hydra.HeadLogic.Rules.Chain.Settlement.workflow`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Chain/Settlement.hs#L128).
- Topology: [`Hydra.HeadLogic.Rules.Chain.Settlement.SettlementTopology`](../../../../hydra-node/src/Hydra/HeadLogic/Rules/Chain/Settlement.hs#L85).

```mermaid
stateDiagram-v2
state "RecordSettlement" as s0
state "ChooseCandidate" as s1
state "RequestNext" as s2
state "Finished" as s3
s0 --> s1
s1 --> s2
s2 --> s3

```

## Snapshot progressing logic

Handles requesting, accepting, collecting and confirming snapshots.

- Machine: [`Hydra.HeadLogic.State.Coordinated.Snapshots.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Snapshots.hs#L88).
- Topology: [`Hydra.HeadLogic.State.Coordinated.Snapshots.Topology.SnapshotTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Snapshots/Topology.hs#L28).

```mermaid
stateDiagram-v2
state "AwaitingRequest" as s0
state "RequestSent" as s1
state "CollectingSignatures" as s2
s0 --> s1 : Request
s0 --> s2 : Accept candidate
s1 --> s0 : Settlement / adoption / administrative reset
s1 --> s2 : Accept candidate
s2 --> s0 : Confirmation / adoption / administrative reset

```

## Transactions on the local ledger

Handles transactions and updates the ledger; also manages decommits.

- Machine: [`Hydra.HeadLogic.State.Coordinated.Transactions.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Transactions.hs#L130).
- Topology: [`Hydra.HeadLogic.State.Coordinated.Transactions.DecommitTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Transactions.hs#L82).

```mermaid
stateDiagram-v2
state "NoDecommit" as s0
state "DecommitPending" as s1
state "AwaitingDecommitSettlement" as s2
s0 --> s1 : Record pending request
s0 --> s2 : Confirm / adopt decommit
s1 --> s0 : Release / settle / administrative reset
s1 --> s2 : Confirm / adopt decommit
s2 --> s0 : Settle / administrative reset

```

## Commits

Handles selection of commits for inclusion.

- Machine: [`Hydra.HeadLogic.State.Coordinated.Commits.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Commits.hs#L54).
- Topology: [`Crem.Topology.TrivialTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Coordinated/Commits.hs#L54) (in the machine signature).

```mermaid
stateDiagram-v2
state "Owned data" as s0

```

## Deposits

Handles recording a deposit, and their activation or expiry.

- Machine: [`Hydra.HeadLogic.State.Deposits.machine`](../../../../hydra-node/src/Hydra/HeadLogic/State/Deposits.hs#L35).
- Topology: [`Crem.Topology.TrivialTopology`](../../../../hydra-node/src/Hydra/HeadLogic/State/Deposits.hs#L35) (in the machine signature).

```mermaid
stateDiagram-v2
state "Owned data" as s0

```
