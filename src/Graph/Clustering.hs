-- | Clustering of a weighted file dependency graph.
--
-- The library owns a small weighted undirected graph whose vertices are files
-- ('Graph.Clustering.Graph.FileGraph'). It provides partitions and explicit
-- cluster identifiers ('Graph.Clustering.Partition'), modularization quality
-- with an incremental state ('Graph.Clustering.MQ'), agglomerative clustering
-- with single, average and complete linkage ('Graph.Clustering.Agglomerative'),
-- and the Bunch hill-climbing and simulated-annealing search
-- ('Graph.Clustering.Bunch').
--
-- @
-- import Graph.Clustering
--
-- let graph = fromWeightedEdges
--       ["api.ts", "db.ts", "util.ts", "ui.ts"]
--       [((0, 1), 3), ((0, 2), 1), ((2, 3), 2)]
--     partition = agglomerate Euclidean Average 2 graph
--     quality = modularizationQuality graph partition
-- in (groups partition, mqValue quality)
-- @
module Graph.Clustering
  ( module Graph.Clustering.Graph
  , module Graph.Clustering.Partition
  , module Graph.Clustering.MQ
  , module Graph.Clustering.Agglomerative
  , module Graph.Clustering.Bunch
  ) where

import Graph.Clustering.Agglomerative
import Graph.Clustering.Bunch
import Graph.Clustering.Graph
import Graph.Clustering.MQ
import Graph.Clustering.Partition
