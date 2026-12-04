module Main (main) where

import Test.Hspec

import qualified Graph.Clustering.AgglomerativeSpec as Agglomerative
import qualified Graph.Clustering.BunchSpec as Bunch
import qualified Graph.Clustering.GraphSpec as Graph
import qualified Graph.Clustering.MQSpec as MQ
import qualified Graph.Clustering.PartitionSpec as Partition

main :: IO ()
main = hspec $ do
  describe "Graph.Clustering" $ do
    Partition.spec
    Graph.spec
    MQ.spec
    Agglomerative.spec
    Bunch.spec
