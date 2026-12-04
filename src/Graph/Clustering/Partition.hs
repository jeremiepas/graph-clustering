-- | Partitions and cluster identifiers.
--
-- A partition assigns every member to exactly one cluster. 'ClusterId' makes
-- the cluster labels explicit, and 'samePartition' compares two partitions by
-- the grouping they induce rather than by their numeric labels.
module Graph.Clustering.Partition
  ( ClusterId
  , mkClusterId
  , unClusterId
  , Partition
  , fromAssignment
  , fromGroups
  , toAssignment
  , groups
  , clusters
  , clusterOf
  , elements
  , size
  , clusterCount
  , samePartition
  ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- | Identifier of one cluster in a 'Partition'.
newtype ClusterId = ClusterIdValue
  { unClusterId :: Int  -- ^ The underlying integer.
  } deriving (Eq, Ord, Show)

-- | A cluster identifier from an integer.
mkClusterId :: Int -> ClusterId
mkClusterId = ClusterIdValue

-- | A partition of a finite set: every element maps to the identifier of its
-- cluster. Labels are opaque; use 'samePartition' to compare groupings.
newtype Partition a = PartitionValue (Map a ClusterId)
  deriving (Eq, Show)

-- | Build a partition from any labelling. Labels are renumbered densely to
-- 'ClusterId' @0, 1, ...@ in ascending order of the original labels.
fromAssignment :: Ord l => Map a l -> Partition a
fromAssignment assignment =
  let labels = Map.fromList
        (zip (Set.toAscList (Set.fromList (Map.elems assignment))) [0 ..])
  in PartitionValue
       (Map.map (\label -> ClusterIdValue (Map.findWithDefault 0 label labels)) assignment)

-- | Build a partition from its groups. An element listed in several groups
-- keeps the last one, and empty groups vanish.
fromGroups :: Ord a => [[a]] -> Partition a
fromGroups groupLists = PartitionValue
  (Map.fromList
    [ (x, ClusterIdValue i) | (i, group) <- zip [0 ..] groupLists, x <- group ])

-- | The assignment of elements to cluster identifiers.
toAssignment :: Partition a -> Map a ClusterId
toAssignment (PartitionValue assignment) = assignment

-- | The groups, each ascending, ordered by their smallest element.
groups :: Ord a => Partition a -> [[a]]
groups (PartitionValue assignment) =
  sortOn smallest
    (Map.elems
      (Map.fromListWith (flip (++))
        [ (cluster, [x]) | (x, cluster) <- Map.toAscList assignment ]))
  where
    smallest [] = Nothing
    smallest (x : _) = Just x

-- | The groups keyed by cluster identifier, each ascending.
clusters :: Partition a -> Map ClusterId [a]
clusters (PartitionValue assignment) =
  Map.fromListWith (flip (++))
    [ (cluster, [x]) | (x, cluster) <- Map.toAscList assignment ]

-- | The cluster of an element, if the element belongs to the partition.
clusterOf :: Ord a => a -> Partition a -> Maybe ClusterId
clusterOf x (PartitionValue assignment) = Map.lookup x assignment

-- | The elements of the partition.
elements :: Partition a -> Set a
elements (PartitionValue assignment) = Map.keysSet assignment

-- | The number of elements in the partition.
size :: Partition a -> Int
size (PartitionValue assignment) = Map.size assignment

-- | The number of non-empty clusters.
clusterCount :: Partition a -> Int
clusterCount = Map.size . clusters

-- | Whether two partitions group the same elements in the same way, ignoring
-- their cluster identifiers.
samePartition :: Ord a => Partition a -> Partition a -> Bool
samePartition p q = groups p == groups q
