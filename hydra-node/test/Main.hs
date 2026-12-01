module Main where

import Hydra.Prelude

import Hydra.API.ClientInputSpec qualified
import Hydra.API.HTTPServerSpec qualified
import Hydra.API.ServerOutputFilterSpec qualified
import Hydra.API.ServerOutputSpec qualified
import Hydra.API.ServerSpec qualified
import Hydra.BehaviorSpec qualified
import Hydra.CBORSpec qualified
import Hydra.Chain.BlockfrostSpec qualified
import Hydra.Chain.Direct.HandlersSpec qualified
import Hydra.Chain.Direct.ScriptRegistrySpec qualified
import Hydra.Chain.Direct.StateSpec qualified
import Hydra.Chain.Direct.TimeHandleSpec qualified
import Hydra.Chain.Direct.TxSpec qualified
import Hydra.Chain.Direct.TxTraceSpec qualified
import Hydra.Chain.Direct.WalletSpec qualified
import Hydra.Chain.ScriptRegistrySpec qualified
import Hydra.ConfigSpec qualified
import Hydra.CryptoSpec qualified
import Hydra.Events.RotationSpec qualified
import Hydra.Events.S3Spec qualified
import Hydra.Events.SQLiteBasedSpec qualified
import Hydra.Events.UDPSpec qualified
import Hydra.HeadLogic.CapacitySpec qualified
import Hydra.HeadLogic.CommitPhaseSpec qualified
import Hydra.HeadLogic.CoordinatedSpec qualified
import Hydra.HeadLogic.DepositSpec qualified
import Hydra.HeadLogic.IncrementalWorkflowSpec qualified
import Hydra.HeadLogic.InputWorkflowSpec qualified
import Hydra.HeadLogic.InterpreterSpec qualified
import Hydra.HeadLogic.LifecycleSpec qualified
import Hydra.HeadLogic.MachineSpec qualified
import Hydra.HeadLogic.OperationWorkflowSpec qualified
import Hydra.HeadLogic.OutcomeSpec qualified
import Hydra.HeadLogic.ProgramSpec qualified
import Hydra.HeadLogic.ReplaySpec qualified
import Hydra.HeadLogic.RulesSpec qualified
import Hydra.HeadLogic.SnapshotDecommitSpec qualified
import Hydra.HeadLogic.SnapshotOwnerSpec qualified
import Hydra.HeadLogic.SnapshotPolicySpec qualified
import Hydra.HeadLogic.SnapshotProgramSpec qualified
import Hydra.HeadLogic.WorkflowSpec qualified
import Hydra.HeadLogicSnapshotSpec qualified
import Hydra.HeadLogicSpec qualified
import Hydra.JSONSchemaSpec qualified
import Hydra.Ledger.Cardano.TimeSpec qualified
import Hydra.Ledger.CardanoSpec qualified
import Hydra.Ledger.SimpleSpec qualified
import Hydra.Logging.AccountingSpec qualified
import Hydra.Logging.MonitoringSpec qualified
import Hydra.LoggingSpec qualified
import Hydra.Model.MockChainSpec qualified
import Hydra.ModelSpec qualified
import Hydra.Network.AuthenticateSpec qualified
import Hydra.Network.EtcdBinarySpec qualified
import Hydra.Network.PolicySpec qualified
import Hydra.NetworkSpec qualified
import Hydra.NetworkVersionsSpec qualified
import Hydra.Node.InputQueueSpec qualified
import Hydra.Node.OutboxSpec qualified
import Hydra.Node.RunSpec qualified
import Hydra.Node.UtilSpec qualified
import Hydra.NodeSpec qualified
import Hydra.OffChainAgreementSpec qualified
import Hydra.OffChainLeaderSpec qualified
import Hydra.OptionsSpec qualified
import Hydra.PartySpec qualified
import Hydra.PersistentQueueSpec qualified
import Hydra.UserValidationRulesSpec qualified
import Hydra.UtilsSpec qualified
import Test.Hydra.TastyMain (defaultMainHydra, testSpec, testSpecs)
import Test.Tasty (DependencyType (AllFinish), after, dependentTestGroup)

main :: IO ()
main =
  defaultMainHydra
    "hydra-node"
    [ testSpec "API.ClientInput" Hydra.API.ClientInputSpec.spec
    , testSpec "API.HTTPServer" Hydra.API.HTTPServerSpec.spec
    , testSpec "API.ServerOutputFilter" Hydra.API.ServerOutputFilterSpec.spec
    , testSpec "API.ServerOutput" Hydra.API.ServerOutputSpec.spec
    , testSpec "API.Server" Hydra.API.ServerSpec.spec
    , testSpec "Behavior" Hydra.BehaviorSpec.spec
    , testSpec "CBOR" Hydra.CBORSpec.spec
    , testSpec "Chain.Blockfrost" Hydra.Chain.BlockfrostSpec.spec
    , testSpec "Chain.Direct.Handlers" Hydra.Chain.Direct.HandlersSpec.spec
    , testSpec "Chain.Direct.ScriptRegistry" Hydra.Chain.Direct.ScriptRegistrySpec.spec
    , testSpec "Chain.Direct.State" Hydra.Chain.Direct.StateSpec.spec
    , testSpec "Chain.Direct.TimeHandle" Hydra.Chain.Direct.TimeHandleSpec.spec
    , testSpec "Chain.Direct.Tx" Hydra.Chain.Direct.TxSpec.spec
    , testSpec "Chain.Direct.TxTrace" Hydra.Chain.Direct.TxTraceSpec.spec
    , testSpec "Chain.Direct.Wallet" Hydra.Chain.Direct.WalletSpec.spec
    , testSpec "Chain.ScriptRegistry" Hydra.Chain.ScriptRegistrySpec.spec
    , testSpec "Config" Hydra.ConfigSpec.spec
    , testSpec "Crypto" Hydra.CryptoSpec.spec
    , testSpec "Events.Rotation" Hydra.Events.RotationSpec.spec
    , testSpec "Events.S3" Hydra.Events.S3Spec.spec
    , testSpec "Events.SQLiteBased" Hydra.Events.SQLiteBasedSpec.spec
    , testSpec "Events.UDP" Hydra.Events.UDPSpec.spec
    , testSpec "HeadLogic.Capacity" Hydra.HeadLogic.CapacitySpec.spec
    , testSpec "HeadLogic.Coordinated" Hydra.HeadLogic.CoordinatedSpec.spec
    , testSpec "HeadLogic.Machine" Hydra.HeadLogic.MachineSpec.spec
    , testSpec "HeadLogic.OperationWorkflow" Hydra.HeadLogic.OperationWorkflowSpec.spec
    , testSpec "HeadLogic.Outcome" Hydra.HeadLogic.OutcomeSpec.spec
    , testSpec "HeadLogic.Interpreter" Hydra.HeadLogic.InterpreterSpec.spec
    , testSpec "HeadLogic.Deposit" Hydra.HeadLogic.DepositSpec.spec
    , testSpec "HeadLogic.CommitPhase" Hydra.HeadLogic.CommitPhaseSpec.spec
    , testSpec "HeadLogic.Lifecycle" Hydra.HeadLogic.LifecycleSpec.spec
    , testSpec "HeadLogic.Workflow" Hydra.HeadLogic.WorkflowSpec.spec
    , testSpec "HeadLogic.Program" Hydra.HeadLogic.ProgramSpec.spec
    , testSpec "HeadLogic.Replay" Hydra.HeadLogic.ReplaySpec.spec
    , testSpec "HeadLogic.IncrementalWorkflow" Hydra.HeadLogic.IncrementalWorkflowSpec.spec
    , testSpec "HeadLogic.Rules" Hydra.HeadLogic.RulesSpec.spec
    , testSpec "HeadLogic.InputWorkflow" Hydra.HeadLogic.InputWorkflowSpec.spec
    , testSpec "HeadLogic.SnapshotPolicy" Hydra.HeadLogic.SnapshotPolicySpec.spec
    , testSpec "HeadLogic.SnapshotProgram" Hydra.HeadLogic.SnapshotProgramSpec.spec
    , testSpec "HeadLogic.SnapshotDecommit" Hydra.HeadLogic.SnapshotDecommitSpec.spec
    , testSpec "HeadLogic.SnapshotOwner" Hydra.HeadLogic.SnapshotOwnerSpec.spec
    , testSpec "HeadLogicSnapshot" Hydra.HeadLogicSnapshotSpec.spec
    , testSpec "HeadLogic" Hydra.HeadLogicSpec.spec
    , testSpec "JSONSchema" Hydra.JSONSchemaSpec.spec
    , testSpec "Ledger.Cardano" Hydra.Ledger.CardanoSpec.spec
    , testSpec "Ledger.Cardano.Time" Hydra.Ledger.Cardano.TimeSpec.spec
    , testSpec "Ledger.Simple" Hydra.Ledger.SimpleSpec.spec
    , testSpec "Logging.Accounting" Hydra.Logging.AccountingSpec.spec
    , testSpec "Logging.Monitoring" Hydra.Logging.MonitoringSpec.spec
    , testSpec "Logging" Hydra.LoggingSpec.spec
    , testSpec "Model.MockChain" Hydra.Model.MockChainSpec.spec
    , testSpec "Model" Hydra.ModelSpec.spec
    , testSpec "Network.Authenticate" Hydra.Network.AuthenticateSpec.spec
    , testSpec "Network.EtcdBinary" Hydra.Network.EtcdBinarySpec.spec
    , testSpec "Network.Policy" Hydra.Network.PolicySpec.spec
    , testSpec "Network" Hydra.NetworkSpec.spec
    , -- Runs last: these tests spawn etcd clusters and are the slowest here.
      --
      -- 'dependentTestGroup' runs them one at a time. They must not overlap
      -- (see 'Hydra.NetworkSpec.etcdSpec'), and it is the only mechanism that
      -- works here: hspec's 'sequential' is discarded by tasty-hspec, and
      -- tasty honours 'NumThreads' only at the top level, where setting it to
      -- 1 would serialise the whole suite. See
      -- https://github.com/UnkindPartition/tasty/issues/406.
      --
      -- 'testSpecs' rather than 'testSpec' because the group only sequences
      -- its direct children, so the tests have to be the children themselves
      -- rather than sit one level down inside a nested group.
      after AllFinish "$2 != \"Network.Etcd\"" . dependentTestGroup "Network.Etcd" AllFinish
        <$> testSpecs Hydra.NetworkSpec.etcdSpec
    , testSpec "NetworkVersions" Hydra.NetworkVersionsSpec.spec
    , testSpec "Node.InputQueue" Hydra.Node.InputQueueSpec.spec
    , testSpec "Node.Outbox" Hydra.Node.OutboxSpec.spec
    , testSpec "Node.Run" Hydra.Node.RunSpec.spec
    , testSpec "Node.Util" Hydra.Node.UtilSpec.spec
    , testSpec "Node" Hydra.NodeSpec.spec
    , testSpec "OffChainAgreement" Hydra.OffChainAgreementSpec.spec
    , testSpec "OffChainLeader" Hydra.OffChainLeaderSpec.spec
    , testSpec "Options" Hydra.OptionsSpec.spec
    , testSpec "Party" Hydra.PartySpec.spec
    , testSpec "PersistentQueue" Hydra.PersistentQueueSpec.spec
    , testSpec "UserValidationRules" Hydra.UserValidationRulesSpec.spec
    , testSpec "Utils" Hydra.UtilsSpec.spec
    ]
