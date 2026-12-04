module Graph.Clustering.AgglomerativeSpec (spec) where

import Data.List (minimumBy, sort)
import Data.Ord (comparing)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as VU
import Test.Hspec
import Test.QuickCheck

import Graph.Clustering.Agglomerative
import Graph.Clustering.Graph
import Graph.Clustering.Partition (groups)

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

-- | A file graph on files @0..n-1@ from weighted pairs.
mdg :: Int -> [((Int, Int), Double)] -> FileGraph
mdg n = fromWeightedEdges [ "f" ++ show i | i <- [0 .. n - 1] ]

row :: FileGraph -> Int -> (VU.Vector Int, VU.Vector Double)
row graph i =
  let adjacent = neighbours graph i
  in (VU.fromList (map fst adjacent), VU.fromList (map snd adjacent))

-- | Random graph with 1..30 files and small integer weights.
genGraph :: Gen FileGraph
genGraph = do
  n <- choose (1, 30)
  let pairs = [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
  chosen <- sublistOf pairs
  weights <- vectorOf (length chosen) (choose (1, 3 :: Int))
  pure (mdg n [ (pair, fromIntegral w) | (pair, w) <- zip chosen weights ])

-- ───────────────────────────────────────────────
-- Naive reference: merge the globally closest pair by
-- (distance, cluster id, cluster id) until K clusters remain.
-- ───────────────────────────────────────────────

naiveMerge :: Int -> ([Int] -> [Int] -> [Int] -> Double -> Double -> Double)
           -> (Int -> Int -> Double) -> Int -> [[Int]]
naiveMerge n _ _ _ | n == 0 = []
naiveMerge n upd d0 k = go (Map.fromList [ (i, [i]) | i <- [0 .. n - 1] ]) dist0
  where
    dist0 = Map.fromList
      [ ((i, j), d0 i j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
    go clusters distances
      | Map.size clusters <= max 1 k = sort (map sort (Map.elems clusters))
      | otherwise =
          let ((a, b), _) = minimumBy
                (comparing (\((x, y), value) -> (value, x, y)))
                (Map.toList distances)
              clusterA = clusters Map.! a
              clusterB = clusters Map.! b
              others = [ c | c <- Map.keys clusters, c /= a, c /= b ]
              look x y = distances Map.! (min x y, max x y)
              distances' = Map.fromList
                ([ ((min a c, max a c),
                    upd clusterA clusterB (clusters Map.! c) (look a c) (look b c))
                 | c <- others ]
                 ++ [ (pair, value) | (pair@(x, y), value) <- Map.toList distances
                                    , x /= a, x /= b, y /= a, y /= b ])
              clusters' = Map.insert a (clusterA ++ clusterB)
                (Map.delete b clusters)
          in go clusters' distances'

lanceWilliams :: Linkage -> [Int] -> [Int] -> [Int] -> Double -> Double -> Double
lanceWilliams linkage clusterA clusterB _ dac dbc = case linkage of
  Single -> min dac dbc
  Complete -> max dac dbc
  Average ->
    (fromIntegral (length clusterA) * dac + fromIntegral (length clusterB) * dbc)
      / fromIntegral (length clusterA + length clusterB)

spec :: Spec
spec = do
  describe "feature rows" $ do
    it "a file's row carries its largest weight on the diagonal" $ do
      let graph = mdg 3 [((0, 1), 5), ((1, 2), 2)]
      (VU.toList (fst (featureRow graph 1)), VU.toList (snd (featureRow graph 1)))
        `shouldBe` ([0, 1, 2], [5, 5, 2])
      featureRow (mdg 2 []) 0 `shouldBe` (VU.empty, VU.empty)

  describe "distances" $ do
    -- rows over 4 files: 0 = (0,3,4,0), 1 = (3,0,0,0), 2 = (4,0,0,0), 3 = 0
    let graph = mdg 4 [((0, 1), 3), ((0, 2), 4)]
        distance k i j = rowDistance k (row graph i) (row graph j)
    it "euclidean on the hand-computed fixture" $ do
      distance Euclidean 0 3 `shouldBe` 5
      distance Euclidean 1 2 `shouldBe` 1
      distance Euclidean 0 1 `shouldBe` sqrt 34
    it "manhattan on the hand-computed fixture" $ do
      distance Manhattan 0 3 `shouldBe` 7
      distance Manhattan 1 2 `shouldBe` 1
    it "cosine: parallel rows are at 0, a zero row is at 1" $ do
      distance Cosine 1 2 `shouldBe` 0
      distance Cosine 0 3 `shouldBe` 1
      distance Cosine 3 3 `shouldBe` 1
    it "every distance is symmetric and non-negative" $ forAll genGraph $ \g ->
      let n = fileCount g
      in conjoin
           [ rowDistance k (row g i) (row g j)
               == rowDistance k (row g j) (row g i)
               .&&. rowDistance k (row g i) (row g j) >= 0
           | k <- [minBound .. maxBound], i <- [0 .. n - 1], j <- [0 .. n - 1] ]

  describe "single linkage" $ do
    let twoGroups = mdg 4 [((0, 1), 5), ((2, 3), 5)]
    it "two obvious groups: every distance gives {{a,b},{c,d}}" $
      [ groups (agglomerate k Single 2 twoGroups) | k <- [minBound .. maxBound] ]
        `shouldBe` replicate 3 [[0, 1], [2, 3]]
    it "exact cluster count: F = 20, q = 5 gives 4 clusters, for every linkage" $ do
      let chain = mdg 20 [ ((i, i + 1), 1) | i <- [0 .. 18] ]
      clusterCountFor 20 5 `shouldBe` 4
      let counts = [ length (groups (agglomerate Cosine l (clusterCountFor 20 5) chain)) | l <- [minBound .. maxBound] ]
      counts `shouldBe` [4, 4, 4]
    it "equals the naive single-linkage merge" $
      forAll genGraph $ \g -> forAll (choose (1, 30)) $ \k ->
        conjoin
          [ groups (agglomerate dist Single k g)
              === naiveMerge (fileCount g) (lanceWilliams Single)
                    (\i j -> rowDistance dist (featureRow g i) (featureRow g j)) k
          | dist <- [minBound .. maxBound] ]

  describe "average and complete linkage" $ do
    it "two obvious groups for every distance and linkage" $
      [ groups (agglomerate k l 2 (mdg 4 [((0, 1), 5), ((2, 3), 5)]))
      | k <- [minBound .. maxBound], l <- [Average, Complete] ]
        `shouldBe` replicate 6 [[0, 1], [2, 3]]
    it "matches the naive O(F^3) reference on random graphs, F <= 30" $
      forAll genGraph $ \g -> forAll (choose (1, 30)) $ \k ->
        conjoin
          [ groups (agglomerate dist link k g)
              === naiveMerge (fileCount g) (lanceWilliams link)
                    (\i j -> rowDistance dist (featureRow g i) (featureRow g j)) k
          | dist <- [minBound .. maxBound], link <- [Average, Complete] ]
    it "the Lance-Williams recurrence equals the definition" $
      forAll genGraph $ \g ->
        let n = fileCount g
            d i j = rowDistance Manhattan (row g i) (row g j)
            half = n `div` 2
            clusterA = [0 .. half - 1]
            clusterB = [half .. n - 2]
            clusterC = [n - 1]
            direct f xs ys = f [ d x y | x <- xs, y <- ys ]
            mean xs = sum xs / fromIntegral (length xs)
        in n >= 3 && not (null clusterA) && not (null clusterB) ==>
             let dac = direct mean clusterA clusterC
                 dbc = direct mean clusterB clusterC
                 mac = direct maximum clusterA clusterC
                 mbc = direct maximum clusterB clusterC
             in abs (lanceWilliams Average clusterA clusterB clusterC dac dbc
                       - direct mean (clusterA ++ clusterB) clusterC) < 1e-9
                  .&&. lanceWilliams Complete clusterA clusterB clusterC mac mbc
                       === direct maximum (clusterA ++ clusterB) clusterC
    it "is deterministic" $ forAll genGraph $ \g ->
      agglomerate Cosine Average 3 g === agglomerate Cosine Average 3 g
    it "returns exactly min K F clusters" $
      forAll genGraph $ \g -> forAll (choose (1, 40)) $ \k ->
        conjoin
          [ length (groups (agglomerate Euclidean l k g))
              === min k (fileCount g)
          | l <- [minBound .. maxBound] ]
