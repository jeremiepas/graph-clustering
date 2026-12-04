module Graph.Clustering.PartitionSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Hspec

import Graph.Clustering.Partition

spec :: Spec
spec = describe "Partition" $ do
  it "renumbers arbitrary assignment labels densely and ascending" $ do
    let partition = fromAssignment
          (Map.fromList [("a", 'x'), ("b", 'a'), ("c", 'x')]) :: Partition String
    toAssignment partition `shouldBe` Map.fromList
      [ ("a", mkClusterId 1), ("b", mkClusterId 0), ("c", mkClusterId 1) ]
    groups partition `shouldBe` [["a", "c"], ["b"]]
    clusterCount partition `shouldBe` 2

  it "builds groups in order and lets the last occurrence win" $ do
    let partition = fromGroups [[2, 1], [], [3, 1 :: Int]] :: Partition Int
    toAssignment partition `shouldBe` Map.fromList
      [ (1, mkClusterId 2), (2, mkClusterId 0), (3, mkClusterId 2) ]
    groups partition `shouldBe` [[1, 3], [2]]
    size partition `shouldBe` 3

  it "keys clusters explicitly and reports an element's cluster" $ do
    let partition = fromGroups [["a", "b"], ["c"]] :: Partition String
    clusters partition `shouldBe` Map.fromList
      [ (mkClusterId 0, ["a", "b"]), (mkClusterId 1, ["c"]) ]
    clusterOf "b" partition `shouldBe` Just (mkClusterId 0)
    clusterOf "z" partition `shouldBe` Nothing
    elements partition `shouldBe` Set.fromList ["a", "b", "c"]

  it "compares the grouping, not the cluster identifiers" $ do
    let p = fromGroups [["a", "b"], ["c"]] :: Partition String
        q = fromGroups [["b", "a"], ["c"]] :: Partition String
        r = fromGroups [["a"], ["b", "c"]] :: Partition String
    samePartition p q `shouldBe` True
    samePartition p r `shouldBe` False

  it "has no clusters when empty" $ do
    let partition = fromGroups [] :: Partition Int
    size partition `shouldBe` 0
    clusterCount partition `shouldBe` 0
    groups partition `shouldBe` []
