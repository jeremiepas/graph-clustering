module Graph.Clustering.MQSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as VU
import Data.List (nub, sort)
import Test.Hspec
import Test.QuickCheck hiding (elements)

import Graph.Clustering.Graph
import Graph.Clustering.MQ
import Graph.Clustering.Partition

spec :: Spec
spec = describe "modularizationQuality" $ do
  describe "cluster factor" $ do
    it "paper example: one intra edge and three external edges give 0.4" $
      clusterFactor 1 3 `shouldBe` 0.4

    it "a closed cluster has factor 1" $
      clusterFactor 5 0 `shouldBe` 1

    it "a cluster with no intra edge has factor 0" $
      clusterFactor 0 7 `shouldBe` 0

  describe "two triangles joined by one edge" $ do
    let graph = twoTriangles 1.0
        partition = fromGroups [[0, 1, 2], [3, 4, 5]]
        result = modularizationQuality graph partition

    it "scores 84/49" $
      abs (mqValue result - 84 / 49) `shouldSatisfy` (< 1e-12)

    it "gives each triangle CF = 6/7, mu = 3 and ext = 1" $ do
      let factor = mqFactors result Map.! mkClusterId 0
      cfIntra factor `shouldBe` 3
      cfExternal factor `shouldBe` 1
      abs (cfValue factor - 6 / 7) `shouldSatisfy` (< 1e-12)
      mqFactors result Map.! mkClusterId 1 `shouldBe` factor

    it "reports the intra fraction, total weight and cluster count" $ do
      abs (mqIntraFraction result - 6 / 7) `shouldSatisfy` (< 1e-12)
      mqTotalWeight result `shouldBe` 7
      mqClusterCount result `shouldBe` 2

  describe "degenerate partitions" $ do
    it "one cluster containing all edges has intra fraction 1 and MQ 1" $ do
      let result = modularizationQuality (twoTriangles 1.0)
            (fromGroups [[0, 1, 2, 3, 4, 5]])
      mqIntraFraction result `shouldBe` 1
      mqValue result `shouldBe` 1

    it "singletons have MQ 0 and intra fraction 0" $ do
      let result = modularizationQuality (twoTriangles 1.0)
            (fromGroups (map (: []) [0 .. 5 :: Int]))
      mqValue result `shouldBe` 0
      mqIntraFraction result `shouldBe` 0
      mqClusterCount result `shouldBe` 6

    it "an empty graph has MQ 0, intra fraction 0 and no clusters" $ do
      let result = modularizationQuality (fromWeightedEdges [] []) (fromGroups [])
      mqValue result `shouldBe` 0
      mqIntraFraction result `shouldBe` 0
      mqClusterCount result `shouldBe` 0

  describe "weights" $ do
    it "scaling every edge weight leaves MQ unchanged" $ do
      let partition = fromGroups [[0, 1, 2], [3, 4, 5]]
          a = modularizationQuality (twoTriangles 1.5) partition
          b = modularizationQuality (twoTriangles 3.0) partition
      abs (mqValue a - mqValue b) `shouldSatisfy` (< 1e-12)
      mqTotalWeight b `shouldBe` 2 * mqTotalWeight a

  describe "incremental maintenance" $ do
    it "a move updates MQ to the full recomputation" $ do
      let graph = twoTriangles 1.0
          partition = fromGroups [[0, 1, 2, 3], [4, 5]]
          state = initialMQState graph partition
          (state', delta) = moveFile graph state 0 (mkClusterId 1)
          full = modularizationQuality graph (mqStatePartition state')
      abs (mqStateValue state' - mqValue full) `shouldSatisfy` (< 1e-9)
      abs (delta - (mqStateValue state' - mqStateValue state)) `shouldSatisfy` (< 1e-9)

    it "stays equal to the full recomputation after every random move" $
      property $ forAll genGraphAndMoves $ \(graph, assignment0raw, moves) ->
        let assignment0 = compactIds assignment0raw
            partition0 = fromAssignment
              (Map.fromList (zip [0 ..] (VU.toList assignment0)))
            check _ [] = []
            check state ((i, target) : rest) =
              let (state', _) = moveFile graph state i (mkClusterId target)
                  full = modularizationQuality graph (mqStatePartition state')
              in (abs (mqStateValue state' - mqValue full) < 1e-9)
                   : check state' rest
        in and (check (initialMQState graph partition0) moves)

  describe "ranges (QuickCheck)" $ do
    it "every CF lies in [0,1] and MQ lies in [0,k]" $
      property $ forAll genGraphAndPartition $ \(graph, partition) ->
        let result = modularizationQuality graph partition
            k = fromIntegral (mqClusterCount result) :: Double
        in all (\factor -> cfValue factor >= 0 && cfValue factor <= 1)
             (Map.elems (mqFactors result))
           && mqValue result >= 0 && mqValue result <= k + 1e-9
           && mqIntraFraction result >= 0 && mqIntraFraction result <= 1 + 1e-12

    it "is deterministic" $
      property $ forAll genGraphAndPartition $ \(graph, partition) ->
        modularizationQuality graph partition
          == modularizationQuality graph partition

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

-- | Files 0,1,2 and 3,4,5 form two triangles joined by the edge 2-3; every
-- edge carries weight @w@.
twoTriangles :: Double -> FileGraph
twoTriangles w = fromWeightedEdges
  (map show [0 .. 5 :: Int])
  [ ((0, 1), w), ((0, 2), w), ((1, 2), w)
  , ((3, 4), w), ((3, 5), w), ((4, 5), w)
  , ((2, 3), w)
  ]

genGraphAndPartition :: Gen (FileGraph, Partition Int)
genGraphAndPartition = do
  n <- choose (1, 12 :: Int)
  edgeTotal <- choose (0, 20 :: Int)
  pairs <- vectorOf edgeTotal
    ((,) <$> choose (0, n - 1) <*> choose (0, n - 1))
  let graph = fromWeightedEdges (map show [0 .. n - 1]) [ (pair, 1.0) | pair <- pairs ]
  k <- choose (1, n)
  assignment <- vectorOf n (choose (0, k - 1))
  pure (graph, fromAssignment (Map.fromList (zip [0 .. n - 1] assignment)))

genGraphAndMoves :: Gen (FileGraph, VU.Vector Int, [(Int, Int)])
genGraphAndMoves = do
  n <- choose (1, 10 :: Int)
  edgeTotal <- choose (0, 20 :: Int)
  pairs <- vectorOf edgeTotal
    ((,) <$> choose (0, n - 1) <*> choose (0, n - 1))
  weights <- vectorOf edgeTotal (fromIntegral <$> choose (1, 3 :: Int))
  let graph = fromWeightedEdges (map show [0 .. n - 1]) (zip pairs weights)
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
