-- | Agglomerative hierarchical clustering of a file graph.
--
-- The feature vector of file @i@ is row @i@ of the weighted adjacency matrix,
-- with the self entry set to the row's largest weight (see 'featureRow').
-- Every linkage (single, average and complete) runs the same algorithm with a
-- cached nearest neighbour per cluster and Lance-Williams updates. It always
-- merges the globally closest pair, ties broken by the smallest pair of
-- cluster identifiers, so the result equals the naive reference exactly.
--
-- Cluster identifiers are the smallest file index in the cluster. The result
-- is a 'Partition' of file indices.
module Graph.Clustering.Agglomerative
  ( Distance(..)
  , Linkage(..)
  , distanceName
  , linkageName
  , Row
  , featureRow
  , rowDistance
  , clusterCountFor
  , agglomerate
  ) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM

import Graph.Clustering.Graph (FileGraph(..), fileCount)
import Graph.Clustering.Partition (Partition, fromGroups)

-- | Distance between two feature rows.
data Distance = Euclidean | Manhattan | Cosine
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Agglomerative linkage rule.
data Linkage = Single | Average | Complete
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Lower-case name of a distance, suitable for reports.
distanceName :: Distance -> String
distanceName distance = case distance of
  Euclidean -> "euclidean"
  Manhattan -> "manhattan"
  Cosine -> "cosine"

-- | Lower-case name of a linkage, suitable for reports.
linkageName :: Linkage -> String
linkageName linkage = case linkage of
  Single -> "single"
  Average -> "average"
  Complete -> "complete"

-- | A sparse feature row: ascending indices paired with their weights.
type Row = (VU.Vector Int, VU.Vector Double)

-- | Feature row of file @i@: row @i@ of the weighted adjacency matrix with
-- the self entry @W[i][i]@ set to the row's largest weight, so two files that
-- depend only on each other get equal rows. A file with no dependency keeps a
-- zero row.
featureRow :: FileGraph -> Int -> Row
featureRow graph i =
  let indices = fgAdj graph V.! i
      weights = fgAdjW graph V.! i
  in if VU.null weights
       then (indices, weights)
       else
         let self = VU.maximum weights
             (lower, upper) = VU.span (< i) indices
             k = VU.length lower
         in ( lower VU.++ VU.singleton i VU.++ upper
            , VU.take k weights VU.++ VU.singleton self VU.++ VU.drop k weights )

-- | Distance between two sparse rows with ascending indices. Cosine distance
-- is @1 - cos@, and @1@ when either row is zero.
rowDistance :: Distance -> Row -> Row -> Double
rowDistance distance (indicesA, weightsA) (indicesB, weightsB) = case distance of
  Euclidean -> sqrt (max 0 (norm2 weightsA + norm2 weightsB - 2 * dot))
  Manhattan -> manhattan
  Cosine
    | normA == 0 || normB == 0 -> 1
    | otherwise -> max 0 (1 - dot / (normA * normB))
  where
    norm2 = VU.foldl' (\acc x -> acc + x * x) 0
    normA = sqrt (norm2 weightsA)
    normB = sqrt (norm2 weightsB)
    shared = go 0 0 []
      where
        go i j acc
          | i >= VU.length indicesA || j >= VU.length indicesB = acc
          | indexA < indexB = go (i + 1) j acc
          | indexA > indexB = go i (j + 1) acc
          | otherwise =
              go (i + 1) (j + 1) ((weightsA VU.! i, weightsB VU.! j) : acc)
          where
            indexA = indicesA VU.! i
            indexB = indicesB VU.! j
    dot = sum [ x * y | (x, y) <- shared ]
    manhattan =
      VU.sum (VU.map abs weightsA) + VU.sum (VU.map abs weightsB)
        - sum [ abs x + abs y - abs (x - y) | (x, y) <- shared ]

-- | Index of pair @i < j@ in a row-major upper triangle of size @n@.
tri :: Int -> Int -> Int -> Int
tri n i j = i * (2 * n - i - 1) `div` 2 + (j - i - 1)

-- | Number of clusters for a divisor: @ceil(F / q)@, at least @1@ when
-- @F > 0@.
clusterCountFor :: Int -> Int -> Int
clusterCountFor fileTotal divisor
  | fileTotal <= 0 = 0
  | otherwise =
      max 1 ((fileTotal + max 1 divisor - 1) `div` max 1 divisor)

-- | Cluster the files into exactly @min k F@ clusters, each an ascending list
-- of file indices. Clusters are ordered by their smallest index.
agglomerate :: Distance -> Linkage -> Int -> FileGraph -> Partition Int
agglomerate distance linkage k graph
  | n == 0 = fromGroups []
  | kk >= n = fromGroups [ [i] | i <- [0 .. n - 1] ]
  | otherwise = fromGroups genericLinkage
  where
    n = fileCount graph
    kk = max 1 k
    fileDistance i j = rowDistance distance (featureRow graph i) (featureRow graph j)

    genericLinkage = runST $ do
      distances <- VUM.new (n * (n - 1) `div` 2) :: ST s (VUM.MVector s Double)
      forM_ [0 .. n - 1] $ \i -> forM_ [i + 1 .. n - 1] $ \j ->
        VUM.write distances (tri n i j) (fileDistance i j)
      sizes <- VUM.replicate n (1 :: Int)
      alive <- VUM.replicate n True
      label <- VU.thaw (VU.generate n id)
      nearest <- VUM.replicate n (-1 :: Int)
      let distance' a b = VUM.read distances (tri n (min a b) (max a b))
          findNearest a = do
            let loop j best bestDistance
                  | j >= n = pure best
                  | j == a = loop (j + 1) best bestDistance
                  | otherwise = do
                      isAlive <- VUM.read alive j
                      if not isAlive
                        then loop (j + 1) best bestDistance
                        else do
                          dj <- distance' a j
                          if best < 0 || dj < bestDistance
                            then loop (j + 1) j dj
                            else loop (j + 1) best bestDistance
            loop 0 (-1) 0
      forM_ [0 .. n - 1] $ \a -> findNearest a >>= VUM.write nearest a
      let step remaining
            | remaining <= kk = pure ()
            | otherwise = do
                let scan a best
                      | a >= n = pure best
                      | otherwise = do
                          isAlive <- VUM.read alive a
                          b <- VUM.read nearest a
                          if not isAlive || b < 0
                            then scan (a + 1) best
                            else do
                              dab <- distance' a b
                              let candidate = (dab, min a b, max a b)
                              scan (a + 1) (case best of
                                Nothing -> Just candidate
                                Just current -> Just (min current candidate))
                bestPair <- scan 0 Nothing
                case bestPair of
                  Nothing -> pure ()
                  Just (_, a, b) -> do
                    sizeA <- VUM.read sizes a
                    sizeB <- VUM.read sizes b
                    forM_ [0 .. n - 1] $ \c -> when (c /= a && c /= b) $ do
                      isAlive <- VUM.read alive c
                      when isAlive $ do
                        dac <- distance' a c
                        dbc <- distance' b c
                        let newDistance = case linkage of
                              Complete -> max dac dbc
                              Average ->
                                (fromIntegral sizeA * dac + fromIntegral sizeB * dbc)
                                  / fromIntegral (sizeA + sizeB)
                              Single -> min dac dbc
                        VUM.write distances (tri n (min a c) (max a c)) newDistance
                    VUM.write sizes a (sizeA + sizeB)
                    VUM.write alive b False
                    forM_ [0 .. n - 1] $ \f -> do
                      cluster <- VUM.read label f
                      when (cluster == b) $ VUM.write label f a
                    forM_ [0 .. n - 1] $ \c -> do
                      isAlive <- VUM.read alive c
                      when isAlive $ do
                        currentNearest <- VUM.read nearest c
                        when (c == a || currentNearest == a || currentNearest == b) $
                          findNearest c >>= VUM.write nearest c
                        when (c /= a && currentNearest /= a && currentNearest /= b) $ do
                          distanceCA <- distance' c a
                          distanceCN <- if currentNearest < 0
                            then pure (1 / 0)
                            else distance' c currentNearest
                          when (distanceCA < distanceCN
                                || (distanceCA == distanceCN && a < currentNearest)) $
                            VUM.write nearest c a
                step (remaining - 1)
      step n
      finalLabel <- VU.freeze label
      pure (toClusters [ (i, finalLabel VU.! i) | i <- [0 .. n - 1] ])

    toClusters assignment =
      let byLabel = Map.fromListWith (flip (++))
            [ (cluster, [i]) | (i, cluster) <- assignment ]
      in sort (map sort (Map.elems byLabel))
