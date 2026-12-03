-- | Outputs together with their lossless on-chain commit representation.
module Hydra.Tx.CommittedUTxO (CommittedUTxO, parseCommittedUTxO, committedUTxO, serializedCommits) where

import Cardano.Api.UTxO qualified as UTxO
import Hydra.Cardano.Api (TxIn, UTxO, pattern ReferenceScript, pattern ReferenceScriptNone, pattern TxOut)
import Hydra.Contract.Commit qualified as Commit
import Hydra.Prelude

-- The source and its serialization cannot be replaced independently.
data CommittedUTxO = CommittedUTxO UTxO [Commit.Commit]

parseCommittedUTxO :: UTxO -> Either TxIn CommittedUTxO
parseCommittedUTxO source = CommittedUTxO source <$> traverse serialize (UTxO.toList source)
 where
  serialize entry@(input, TxOut _ _ _ referenceScript) = case referenceScript of
    ReferenceScriptNone -> maybe (Left input) Right (Commit.serializeCommit entry)
    ReferenceScript{} -> Left input

committedUTxO :: CommittedUTxO -> UTxO
committedUTxO (CommittedUTxO source _) = source

serializedCommits :: CommittedUTxO -> [Commit.Commit]
serializedCommits (CommittedUTxO _ commits) = commits
