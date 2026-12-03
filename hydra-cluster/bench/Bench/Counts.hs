module Bench.Counts (
  TransactionCount,
  transactionCount,
  defaultTransactionCount,
  ClusterSize,
  clusterSize,
  defaultClusterSize,
  defaultClusterSizes,
  PositiveCount,
  positiveCount,
  defaultPeerPause,
  LifecycleCount,
  lifecycleCount,
  defaultLifecycleCount,
) where

import Hydra.Chain (maximumNumberOfParties)
import Hydra.Prelude hiding (Read, Show)
import Text.Read (Read (readsPrec))
import Text.Show (Show)

newtype TransactionCount = TransactionCount Int
  deriving stock (Eq, Ord)
  deriving newtype (Show)

newtype ClusterSize = ClusterSize Int
  deriving stock (Eq, Ord)
  deriving newtype (Show)

newtype PositiveCount = PositiveCount Int
  deriving stock (Eq, Ord)
  deriving newtype (Show)

newtype LifecycleCount = LifecycleCount Int
  deriving stock (Eq, Ord)
  deriving newtype (Show)

readCount :: Int -> Int -> (Int -> a) -> Int -> String -> [(a, String)]
readCount lower upper wrap precedence input =
  [ (wrap (fromInteger n), rest)
  | (n, rest) <- readsPrec @Integer precedence input
  , n >= toInteger lower
  , n <= toInteger upper
  ]

instance Read TransactionCount where readsPrec = readCount 0 maxBound TransactionCount

instance Read ClusterSize where readsPrec = readCount 1 maximumNumberOfParties ClusterSize

instance Read PositiveCount where readsPrec = readCount 1 maxBound PositiveCount

instance Read LifecycleCount where readsPrec = readCount 3 maxBound LifecycleCount

transactionCount :: TransactionCount -> Int
transactionCount (TransactionCount n) = n

clusterSize :: ClusterSize -> Int
clusterSize (ClusterSize n) = n

positiveCount :: PositiveCount -> Int
positiveCount (PositiveCount n) = n

lifecycleCount :: LifecycleCount -> Int
lifecycleCount (LifecycleCount n) = n

defaultTransactionCount :: TransactionCount
defaultTransactionCount = TransactionCount 100

defaultClusterSize :: ClusterSize
defaultClusterSize = ClusterSize 3

defaultClusterSizes :: NonEmpty ClusterSize
defaultClusterSizes = ClusterSize 1 :| [ClusterSize 2, ClusterSize 3]

defaultPeerPause :: PositiveCount
defaultPeerPause = PositiveCount 20

defaultLifecycleCount :: LifecycleCount
defaultLifecycleCount = LifecycleCount 100
