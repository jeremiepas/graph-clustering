module Graph.Clustering.GraphSpec (spec) where

import Test.Hspec

import Graph.Clustering.Graph

spec :: Spec
spec = describe "FileGraph" $ do
  it "indexes files by their position in the input list" $ do
    let graph = fromWeightedEdges ["z.ts", "a.ts", "m.ts"] [((0, 2), 1)]
    files graph `shouldBe` ["z.ts", "a.ts", "m.ts"]
    fileCount graph `shouldBe` 3
    edges graph `shouldBe` [(0, 2, 1)]

  it "normalises pairs, drops self and out-of-range pairs, and sums duplicates" $ do
    let graph = fromWeightedEdges ["a.ts", "b.ts", "c.ts"]
          [ ((1, 0), 2)
          , ((0, 1), 3)
          , ((2, 2), 99)
          , ((0, 9), 5)
          , ((-1, 0), 7)
          ]
    edges graph `shouldBe` [(0, 1, 5)]
    edgeCount graph `shouldBe` 1
    totalWeight graph `shouldBe` 5

  it "keeps adjacency symmetric, ascending and parallel to its weights" $ do
    let graph = fromWeightedEdges ["a.ts", "b.ts", "c.ts"]
          [((1, 2), 4), ((0, 2), 2), ((0, 1), 3)]
    neighbours graph 0 `shouldBe` [(1, 3), (2, 2)]
    neighbours graph 1 `shouldBe` [(0, 3), (2, 4)]
    neighbours graph 2 `shouldBe` [(0, 2), (1, 4)]

  it "gives an out-of-range vertex no neighbours" $ do
    let graph = fromWeightedEdges ["a.ts"] []
    neighbours graph (-1) `shouldBe` []
    neighbours graph 1 `shouldBe` []
