{-# LANGUAGE StrictData #-}
-- | Bunch modularization quality (TurboMQ) for a partition of a file graph.
--
-- For clusters @i = 1..k@:
--
-- > MQ   = sum_i CF_i
-- > CF_i = 0                                  when mu_i = 0
-- > CF_i = 2 mu_i / (2 mu_i + ext_i)          otherwise
--
-- where @mu_i@ is the total weight of edges inside cluster @i@ and @ext_i@ is
-- the total weight of edges with exactly one endpoint in @i@. Every edge is
-- counted once; edges touching a file absent from the partition are ignored.
--
-- 'modularizationQuality' computes a complete score. 'initialMQState' together
-- with 'moveFile' maintains the same score incrementally: a move touches only
-- the source and destination clusters.
module Graph.Clustering.MQ
  ( ClusterFactor(..)
  , MQResult(..)
  , clusterFactor
  , modularizationQuality
  , MQState
  , initialMQState
  , mqStateValue
  , mqStateResult
  , mqStatePartition
  , moveFile
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Graph.Clustering.Graph (FileGraph, edges, neighbours)
import Graph.Clustering.Partition
  ( ClusterId
  , Partition
  , fromAssignment
  , toAssignment
  )

-- | One cluster's intra weight, external weight and cluster factor.
data ClusterFactor = ClusterFactor
  { cfIntra    :: Double  -- ^ @mu_i@, the weight inside the cluster
  , cfExternal :: Double  -- ^ @ext_i@, the weight leaving the cluster
  , cfValue    :: Double  -- ^ @CF_i@ in @[0, 1]@
  } deriving (Eq, Show)

-- | The scored partition.
data MQResult = MQResult
  { mqValue         :: Double                     -- ^ @MQ = sum_i CF_i@
  , mqClusterCount  :: Int                        -- ^ the number of clusters @k@
  , mqIntraFraction :: Double                     -- ^ internal weight divided by total edge weight
  , mqTotalWeight   :: Double                     -- ^ total weight of the scored edges
  , mqFactors       :: Map ClusterId ClusterFactor -- ^ the factor of each cluster
  } deriving (Eq, Show)

-- | The cluster factor formula on its two aggregates.
clusterFactor :: Double -> Double -> Double
clusterFactor mu ext
  | mu <= 0 = 0
  | otherwise = (2 * mu) / (2 * mu + ext)

-- | The modularization quality of a partition of a file graph.
modularizationQuality :: FileGraph -> Partition Int -> MQResult
modularizationQuality graph = mqStateResult . initialMQState graph

-- | The incrementally maintained state of a partition's MQ.
data MQState = MQState
  { mqsAssignment :: Map Int ClusterId
  , mqsSizes      :: Map ClusterId Int
  , mqsMu         :: Map ClusterId Double
  , mqsExternal   :: Map ClusterId Double
  , mqsTotal      :: Double
  , mqsValue      :: Double
  } deriving (Eq, Show)

-- | Initialise an incremental MQ state from a partition.
initialMQState :: FileGraph -> Partition Int -> MQState
initialMQState graph partition =
  let assignment = toAssignment partition
      sizes = Map.fromListWith (+)
        [ (cluster, 1 :: Int) | cluster <- Map.elems assignment ]
      step (muAcc, extAcc, totalAcc) (u, v, w)
        | u == v = (muAcc, extAcc, totalAcc)
        | otherwise =
            case (Map.lookup u assignment, Map.lookup v assignment) of
              (Just cu, Just cv)
                | cu == cv ->
                    (Map.insertWith (+) cu w muAcc, extAcc, totalAcc + w)
                | otherwise ->
                    ( muAcc
                    , Map.insertWith (+) cu w (Map.insertWith (+) cv w extAcc)
                    , totalAcc + w )
              _ -> (muAcc, extAcc, totalAcc)
      (mu, ext, total) =
        foldl step (Map.empty, Map.empty, 0) (edges graph)
      factors = factorsOf sizes mu ext
      value = sum (map cfValue (Map.elems factors))
  in MQState
       { mqsAssignment = assignment
       , mqsSizes = sizes
       , mqsMu = mu
       , mqsExternal = ext
       , mqsTotal = total
       , mqsValue = value
       }

-- | The current MQ value of an incremental state.
mqStateValue :: MQState -> Double
mqStateValue = mqsValue

-- | The complete result for the partition currently held by an incremental
-- state.
mqStateResult :: MQState -> MQResult
mqStateResult state =
  let factors = factorsOf (mqsSizes state) (mqsMu state) (mqsExternal state)
      intra = sum (Map.elems (mqsMu state))
      total = mqsTotal state
      intraFraction = if total <= 0 then 0 else intra / total
  in MQResult
       { mqValue = mqsValue state
       , mqClusterCount = Map.size (mqsSizes state)
       , mqIntraFraction = intraFraction
       , mqTotalWeight = total
       , mqFactors = factors
       }

-- | The partition currently held by an incremental state.
mqStatePartition :: MQState -> Partition Int
mqStatePartition = fromAssignment . mqsAssignment

-- | Move a file to a cluster and return the new state together with the
-- change in MQ. A file absent from the state, or a move to its current
-- cluster, leaves the state unchanged and returns @0@.
moveFile :: FileGraph -> MQState -> Int -> ClusterId -> (MQState, Double)
moveFile graph state file target =
  case Map.lookup file (mqsAssignment state) of
    Nothing -> (state, 0)
    Just source
      | source == target -> (state, 0)
      | otherwise ->
          let (wSource, wTarget, wOther) = neighbourWeights graph state file source target
              muSource = Map.findWithDefault 0 source (mqsMu state)
              extSource = Map.findWithDefault 0 source (mqsExternal state)
              muTarget = Map.findWithDefault 0 target (mqsMu state)
              extTarget = Map.findWithDefault 0 target (mqsExternal state)
              muSource' = muSource - wSource
              extSource' = extSource - (wTarget + wOther) + wSource
              muTarget' = muTarget + wTarget
              extTarget' = extTarget - wTarget + (wSource + wOther)
              oldValue = clusterFactor muSource extSource
                       + clusterFactor muTarget extTarget
              newValue = clusterFactor muSource' extSource'
                       + clusterFactor muTarget' extTarget'
              delta = newValue - oldValue
              sourceSize = Map.findWithDefault 0 source (mqsSizes state)
              targetSize = Map.findWithDefault 0 target (mqsSizes state)
              assignment' = Map.insert file target (mqsAssignment state)
              mu' = Map.insert target muTarget'
                      (if sourceSize <= 1 then Map.delete source (mqsMu state)
                       else Map.insert source muSource' (mqsMu state))
              ext' = Map.insert target extTarget'
                       (if sourceSize <= 1 then Map.delete source (mqsExternal state)
                        else Map.insert source extSource' (mqsExternal state))
              sizes' = Map.insert target (targetSize + 1)
                         (if sourceSize <= 1 then Map.delete source (mqsSizes state)
                          else Map.insert source (sourceSize - 1) (mqsSizes state))
          in ( state { mqsAssignment = assignment'
                     , mqsSizes = sizes'
                     , mqsMu = mu'
                     , mqsExternal = ext'
                     , mqsValue = mqsValue state + delta
                     }
             , delta )

-- | Weights from a file to its source cluster, its target cluster and
-- everywhere else.
neighbourWeights :: FileGraph -> MQState -> Int -> ClusterId -> ClusterId
                 -> (Double, Double, Double)
neighbourWeights graph state file source target =
  foldl add (0, 0, 0) (neighbours graph file)
  where
    add (wSource, wTarget, wOther) (neighbour, weight) =
      case Map.lookup neighbour (mqsAssignment state) of
        Just cluster
          | cluster == source -> (wSource + weight, wTarget, wOther)
          | cluster == target -> (wSource, wTarget + weight, wOther)
        _ -> (wSource, wTarget, wOther + weight)

factorsOf :: Map ClusterId Int -> Map ClusterId Double -> Map ClusterId Double
          -> Map ClusterId ClusterFactor
factorsOf sizes mu ext =
  Map.fromList
    [ (cluster, ClusterFactor intra external (clusterFactor intra external))
    | cluster <- Map.keys sizes
    , let intra = Map.findWithDefault 0 cluster mu
    , let external = Map.findWithDefault 0 cluster ext
    ]
