-- | A weighted, undirected graph whose vertices are files.
--
-- This is the graph the rest of the library clusters: a vertex is a file and
-- an edge carries the weight of the dependency between two files. Build one
-- with 'fromWeightedEdges'; the adapters that fold an application's richer
-- graph into these file pairs live outside this library.
module Graph.Clustering.Graph
  ( FileGraph(..)
  , fromWeightedEdges
  , files
  , fileCount
  , edgeCount
  , totalWeight
  , edges
  , neighbours
  ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU

-- | A weighted, undirected graph of files. Vertices are file indices into
-- 'fgFiles'; each edge is stored once with @fgEdgeU < fgEdgeV@.
data FileGraph = FileGraph
  { fgFiles :: V.Vector FilePath           -- ^ file names, index = vertex id
  , fgEdgeU :: VU.Vector Int               -- ^ smaller endpoint of each edge
  , fgEdgeV :: VU.Vector Int               -- ^ larger endpoint of each edge
  , fgEdgeW :: VU.Vector Double            -- ^ weight of each edge
  , fgAdj   :: V.Vector (VU.Vector Int)    -- ^ neighbours of each vertex, ascending
  , fgAdjW  :: V.Vector (VU.Vector Double) -- ^ weights parallel to 'fgAdj'
  } deriving (Eq, Show)

-- | Build a file graph from file names and weighted pairs of file indices.
--
-- File @i@ in the list is vertex @i@. Pairs are normalised so that the smaller
-- endpoint comes first; self-pairs and indices outside the file list are
-- dropped, and repeated pairs have their weights summed. The result is
-- deterministic: the same input gives the same graph.
fromWeightedEdges :: [FilePath] -> [((Int, Int), Double)] -> FileGraph
fromWeightedEdges names rawPairs =
  let n = length names
      normalise ((u, v), w)
        | u == v || u < 0 || v < 0 || u >= n || v >= n = Nothing
        | otherwise = Just ((min u v, max u v), w)
      pairs = Map.toAscList (Map.fromListWith (+) [ p | Just p <- map normalise rawPairs ])
      adjacency = Map.fromListWith (++)
        (concat [ [ (i, [(j, w)]), (j, [(i, w)]) ] | ((i, j), w) <- pairs ])
      neighboursOf i = sortOn fst (Map.findWithDefault [] i adjacency)
      adjacencyLists = [ neighboursOf i | i <- [0 .. n - 1] ]
  in FileGraph
       { fgFiles = V.fromList names
       , fgEdgeU = VU.fromList [ i | ((i, _), _) <- pairs ]
       , fgEdgeV = VU.fromList [ j | ((_, j), _) <- pairs ]
       , fgEdgeW = VU.fromList [ w | (_, w) <- pairs ]
       , fgAdj = V.fromList [ VU.fromList (map fst list) | list <- adjacencyLists ]
       , fgAdjW = V.fromList [ VU.fromList (map snd list) | list <- adjacencyLists ]
       }

-- | The file names, in vertex order.
files :: FileGraph -> [FilePath]
files = V.toList . fgFiles

-- | The number of files (vertices).
fileCount :: FileGraph -> Int
fileCount = V.length . fgFiles

-- | The number of distinct file pairs (edges). A repeated pair counts once.
edgeCount :: FileGraph -> Int
edgeCount = VU.length . fgEdgeU

-- | The sum of all edge weights.
totalWeight :: FileGraph -> Double
totalWeight = VU.sum . fgEdgeW

-- | All edges as @(smaller, larger, weight)@, in ascending pair order.
edges :: FileGraph -> [(Int, Int, Double)]
edges g =
  [ (fgEdgeU g VU.! e, fgEdgeV g VU.! e, fgEdgeW g VU.! e)
  | e <- [0 .. edgeCount g - 1]
  ]

-- | The neighbours of a vertex and the weight of each incident edge, in
-- ascending neighbour order. Out-of-range vertices have no neighbours.
neighbours :: FileGraph -> Int -> [(Int, Double)]
neighbours g i
  | i < 0 || i >= fileCount g = []
  | otherwise =
      zip (VU.toList (fgAdj g V.! i)) (VU.toList (fgAdjW g V.! i))
