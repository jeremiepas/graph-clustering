{-# LANGUAGE ScopedTypeVariables #-}
module Graph.Clustering.BunchSpec (spec) where

import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as VU
import Test.Hspec
import Test.QuickCheck

import Graph.Clustering.Bunch
import Graph.Clustering.Graph
import Graph.Clustering.Partition (fromGroups, groups)

spec :: Spec
spec = do
  searchSpec
  realProjectsSpec

-- ───────────────────────────────────────────────
-- Search
-- ───────────────────────────────────────────────

searchSpec :: Spec
searchSpec = describe "bunchSearch (hill climbing over partitions)" $ do
  let seeds = [0 .. 31] :: [Int]
      cfg = defaultBunchConfig
      -- two 5-cliques joined by one edge: MQ = 2 * (2*10 / (2*10 + 1))
      twoCliquesMQ = 2 * (20 / 21) :: Double

  describe "two cliques" $ do
    it "converges to the two cliques for every seed in 0..31" $
      mapM_ (\s -> do
        let result = bunchSearch cfg (fromIntegral s) twoCliques
        abs (brFinalMQ result - twoCliquesMQ) `shouldSatisfy` (< 1e-9)
        groups (brPartition result) `shouldBe` [[0 .. 4], [5 .. 9]]
        brFinalClusters result `shouldBe` 2) seeds

    it "MQ never decreases across iterations without annealing" $
      mapM_ (\s -> do
        let trace = brMQTrace (bunchSearch cfg (fromIntegral s) twoCliques)
        and (zipWith (<=) trace (drop 1 trace)) `shouldBe` True) seeds

    it "the random start is recorded and is not better than the final MQ" $
      mapM_ (\s -> do
        let result = bunchSearch cfg (fromIntegral s) twoCliques
        brStartMQ result `shouldSatisfy` (<= brFinalMQ result + 1e-12)
        brStartClusters result `shouldSatisfy` (\k -> k >= 1 && k <= 10)) seeds

  describe "threshold" $ do
    it "thresholds 0, 50 and 100 reach the same MQ from the same seed" $
      mapM_ (\s -> do
        let mqs = [ brFinalMQ (bunchSearch cfg { bcThreshold = eta }
                    (fromIntegral s) twoCliques)
                  | eta <- [0, 50, 100] ]
        mapM_ (\mq -> abs (mq - twoCliquesMQ) `shouldSatisfy` (< 1e-9)) mqs)
        [0 .. 7 :: Int]

    it "counts MQ evaluations and iterations" $ do
      let result = bunchSearch cfg 3 twoCliques
      brEvaluations result `shouldSatisfy` (> 0)
      brIterations result `shouldSatisfy` (> 0)
      brIterations result `shouldSatisfy` (< bcMaxIterations cfg)

  describe "building blocks" $ do
    it "open a cluster that no single move can" $ do
      let graph = fromWeightedEdges (fileNames 4) [((0, 1), 1), ((2, 3), 1)]
          result = bunchSearchFrom cfg 0 (VU.fromList [0, 0, 0, 0]) graph
      brFinalMQ result `shouldBe` 2
      groups (brPartition result) `shouldBe` [[0, 1], [2, 3]]
      brStartMQ result `shouldBe` 1

  describe "simulated annealing" $ do
    it "is off by default: no non-improving candidate is accepted" $
      mapM_ (\s ->
        brAnnealingAccepts (bunchSearch cfg (fromIntegral s) twoCliques)
          `shouldBe` 0) seeds

    it "with T0 = 100 and alpha = 0.99 the search terminates and reports acceptances" $
      mapM_ (\s -> do
        let result = bunchSearch cfg { bcAnnealing = Just (100, 0.99) }
              (fromIntegral s) twoCliques
        brIterations result `shouldSatisfy` (<= bcMaxIterations cfg)
        brAnnealingAccepts result `shouldSatisfy` (>= 0)
        brFinalMQ result `shouldSatisfy` (\mq -> mq >= 0 && mq <= 10))
        [0 .. 7 :: Int]

  describe "population and determinism" $ do
    it "bunchCluster is reproducible and picks the highest MQ, lowest seed on ties" $ do
      let result = bunchCluster cfg { bcPopulation = 6, bcSeed = 10 } twoCliques
      result `shouldBe` bunchCluster cfg { bcPopulation = 6, bcSeed = 10 } twoCliques
      map brSeed (bresRuns result) `shouldBe` [10 .. 15]
      let best = bresBest result
          top = [ brSeed run | run <- bresRuns result
                , brFinalMQ run >= brFinalMQ best - 1e-12 ]
      brSeed best `shouldBe` minimum top

    it "the same graph gives the same partition" $
      bunchCluster cfg twoCliques `shouldBe` bunchCluster cfg twoCliques

  describe "incremental MQ (QuickCheck)" $ do
    it "the running MQ after every move equals the full recompute within 1e-9" $
      property $ forAll genGraphAndMoves $ \(graph, assignment0raw, moves) ->
        -- Work in the compressed label space so a move's target means the
        -- same cluster on both sides.
        let assignment0 = compactIds assignment0raw
            incremental = replayMoves graph assignment0 moves
            states = drop 1
              (scanl (\a (i, target) -> a VU.// [(i, target)]) assignment0 moves)
            full = map (mqOfAssignment graph) states
        in and (zipWith (\x y -> abs (x - y) < 1e-9) incremental full)

  it "canonicalPartition orders clusters by smallest member" $
    canonicalPartition (VU.fromList [1, 0, 1, 2]) `shouldBe` [[0, 2], [1], [3]]

  describe "scale check" $ do
    it "terminates under the iteration cap on a 200-file chain" $ do
      let graph = fromWeightedEdges (fileNames 200)
            [ ((i, i + 1), 1) | i <- [0 .. 198] ]
          result = bunchSearch cfg 0 graph
      brIterations result `shouldSatisfy` (< bcMaxIterations cfg)
      brFinalMQ result `shouldSatisfy` (> 0)
      brFinalClusters result `shouldSatisfy` (\k -> k >= 1 && k <= 200)

-- | Files f0..f4 and f5..f9 as two 5-cliques, bridged by the edge 4-5.
twoCliques :: FileGraph
twoCliques = fromWeightedEdges (fileNames 10)
  ([ ((i, j), 1) | i <- [0 .. 4], j <- [i + 1 .. 4] ]
   ++ [ ((i, j), 1) | i <- [5 .. 9], j <- [i + 1 .. 9] ]
   ++ [ ((4, 5), 1) ])

fileNames :: Int -> [FilePath]
fileNames n = [ "f" ++ show i | i <- [0 .. n - 1] ]

genGraphAndMoves :: Gen (FileGraph, VU.Vector Int, [(Int, Int)])
genGraphAndMoves = do
  n <- choose (1, 10 :: Int)
  edgeTotal <- choose (0, 20 :: Int)
  pairs <- vectorOf edgeTotal
    ((,) <$> choose (0, n - 1) <*> choose (0, n - 1))
  weights <- vectorOf edgeTotal (elements [1, 2, 3 :: Double])
  let graph = fromWeightedEdges (fileNames n) (zip pairs weights)
  k <- choose (1, n)
  assignment0 <- VU.fromList <$> vectorOf n (choose (0, k - 1))
  moveTotal <- choose (0, 12 :: Int)
  moves <- vectorOf moveTotal
    ((,) <$> choose (0, n - 1) <*> choose (0, n - 1))
  pure (graph, assignment0, moves)

-- | Relabel cluster identifiers to 0..k-1 in ascending order of the original
-- identifiers.
compactIds :: VU.Vector Int -> VU.Vector Int
compactIds values =
  let table = Map.fromList (zip (sort (nub (VU.toList values))) [0 ..])
  in VU.map (\cluster -> Map.findWithDefault 0 cluster table) values

-- ───────────────────────────────────────────────
-- Large graphs
-- ───────────────────────────────────────────────

realProjectsSpec :: Spec
realProjectsSpec = do
  describe "splitBySubtree" $ do
    it "splits by directory and keeps root files together" $ do
      let paths = [ "src/a/" ++ show i ++ ".ts" | i <- [1 .. 5 :: Int] ]
               ++ [ "src/b/" ++ show i ++ ".ts" | i <- [1 .. 5 :: Int] ]
               ++ ["x.ts", "y.ts"]
      splitBySubtree 6 paths `shouldBe` [[0 .. 4], [5 .. 9], [10, 11]]

    it "cuts a single directory into consecutive chunks" $
      splitBySubtree 4 [ "lib/" ++ [c] ++ ".ts" | c <- ['a' .. 'j'] ]
        `shouldBe` [[0 .. 3], [4 .. 7], [8, 9]]

    it "chunks partition the input and respect the maximum" $
      property $ forAll genPaths $ \(maxN, paths) ->
        let chunks = splitBySubtree maxN paths
        in sort (concat chunks) == [0 .. length paths - 1]
           && all ((<= max 1 maxN) . length) chunks
           && not (any null chunks)

    it "is a deterministic function of the path list" $
      property $ forAll genPaths $ \(maxN, paths) ->
        splitBySubtree maxN paths == splitBySubtree maxN paths

  describe "refinePartition" $ do
    it "never lowers MQ and returns a partition of the same files" $
      property $ forAll genGraphAndMoves $ \(graph, assignment0, _) ->
        let (assignment1, _, passes) = refinePartition graph assignment0
        in VU.length assignment1 == VU.length assignment0
           && mqOfAssignment graph assignment1
                >= mqOfAssignment graph assignment0 - 1e-9
           && passes <= maxRefinePasses

    it "is idempotent on its own output" $
      property $ forAll genGraphAndMoves $ \(graph, assignment0, _) ->
        let (assignment1, _, _) = refinePartition graph assignment0
            (_, moves2, _) = refinePartition graph assignment1
        in moves2 == 0

    it "absorbs a file left alone next to its clique" $ do
      let start = VU.fromList (10 : replicate 4 0 ++ replicate 5 1)
          (assignment1, moves, _) = refinePartition twoCliques start
      groups (fromGroups (canonicalPartition assignment1))
        `shouldBe` [[0 .. 4], [5 .. 9]]
      moves `shouldSatisfy` (>= 1)

  describe "bunchClusterPartitioned" $ do
    let cfg = defaultBunchConfig { bcPopulation = 2 }
    it "runs one search when the graph fits one run, and refinement changes nothing" $ do
      let result = bunchClusterPartitioned 500 cfg twoCliques
      prRuns result `shouldBe` [10]
      groups (prPartition result) `shouldBe` [[0 .. 4], [5 .. 9]]
      prMoves result `shouldBe` 0

    it "splits by sub-tree above the per-run size and recovers both cliques" $ do
      let graph = fromWeightedEdges
            ([ "a/" ++ show i ++ ".ts" | i <- [0 .. 4 :: Int] ]
             ++ [ "b/" ++ show i ++ ".ts" | i <- [0 .. 4 :: Int] ])
            (pairsOf twoCliques)
          result = bunchClusterPartitioned 5 cfg graph
      prRuns result `shouldBe` [5, 5]
      groups (prPartition result) `shouldBe` [[0 .. 4], [5 .. 9]]

    it "absorbs a cross-sub-tree singleton" $ do
      -- a/0..3 form a clique; c/x.ts imports all of them and sits alone.
      let names = [ "a/" ++ show i ++ ".ts" | i <- [0 .. 3 :: Int] ] ++ ["c/x.ts"]
          graph = fromWeightedEdges names
            ([ ((i, j), 1) | i <- [0 .. 3], j <- [i + 1 .. 3] ]
             ++ [ ((i, 4), 1) | i <- [0 .. 3] ])
          result = bunchClusterPartitioned 4 cfg graph
      prRuns result `shouldBe` [4, 1]
      groups (prPartition result) `shouldBe` [[0 .. 4]]
      prMoves result `shouldSatisfy` (>= 1)
      prMQ result `shouldSatisfy`
        (> mqOfAssignment graph (VU.fromList [0, 0, 0, 0, 1]))

    it "is deterministic for a fixed seed" $ do
      let graph = fromWeightedEdges
            ([ "a/" ++ show i ++ ".ts" | i <- [0 .. 4 :: Int] ]
             ++ [ "b/" ++ show i ++ ".ts" | i <- [0 .. 4 :: Int] ])
            (pairsOf twoCliques)
      bunchClusterPartitioned 3 cfg graph
        `shouldBe` bunchClusterPartitioned 3 cfg graph

-- | The weighted pairs of a graph, to rebuild it under other file names.
pairsOf :: FileGraph -> [((Int, Int), Double)]
pairsOf graph = [ ((u, v), w) | (u, v, w) <- edges graph ]

-- | A per-run maximum and an ascending, duplicate-free list of nested paths.
genPaths :: Gen (Int, [FilePath])
genPaths = do
  maxN <- choose (1, 12 :: Int)
  pathTotal <- choose (0, 60 :: Int)
  paths <- vectorOf pathTotal $ do
    depth <- choose (0, 3 :: Int)
    directories <- vectorOf depth (elements ["src", "lib", "a", "b", "c"])
    file <- elements [ [c] ++ ".ts" | c <- ['a' .. 'h'] ]
    pure (concatMap (++ "/") directories ++ file)
  pure (maxN, sort (nub paths))
