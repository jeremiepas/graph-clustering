{-# LANGUAGE StrictData #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The Bunch search-based modularization algorithm.
--
-- The search runs over partitions of a weighted file graph. Candidates are
-- neighbouring partitions (one file moved to another cluster or to a new
-- singleton) and building-block partitions (a new cluster of exactly two files
-- joined by an edge), considered in canonical order. The threshold selects
-- next-ascent, steepest-ascent or a value in between. Simulated annealing
-- accepts a worsening candidate with probability @exp(delta / T)@ and cools
-- @T@ by a fixed factor after every draw.
--
-- MQ is maintained incrementally: a move touches only the source and
-- destination clusters. Every random draw comes from a seeded generator, and
-- files are indexed before any draw, so a run is a deterministic function of
-- the graph, the configuration and the seed.
module Graph.Clustering.Bunch
  ( -- * Configuration and results
    BunchConfig(..)
  , defaultBunchConfig
  , BunchRun(..)
  , BunchResult(..)
    -- * Search
  , bunchCluster
  , bunchSearch
  , bunchSearchFrom
    -- * Large graphs
  , PartitionedResult(..)
  , bunchClusterPartitioned
  , splitBySubtree
  , refinePartition
  , maxRefinePasses
    -- * Partition and scoring helpers
  , mqOfAssignment
  , intraOfAssignment
  , replayMoves
  , canonicalPartition
  , assignmentOf
  ) where

import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.List (sortOn, partition)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.STRef
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM
import Data.Word (Word64)

import Graph.Clustering.Graph
  ( FileGraph(..)
  , fileCount
  , fromWeightedEdges
  , totalWeight
  )
import Graph.Clustering.Internal
  ( Gen
  , mkGen
  , uniformInt
  , uniformDouble
  )
import qualified Graph.Clustering.MQ as MQ
import Graph.Clustering.Partition
  ( mkClusterId
  , Partition
  , fromAssignment
  , fromGroups
  , groups
  )

-- ───────────────────────────────────────────────
-- Configuration and results
-- ───────────────────────────────────────────────

-- | Parameters of the search.
data BunchConfig = BunchConfig
  { bcSeed          :: Word64                 -- ^ first seed of the population
  , bcPopulation    :: Int                    -- ^ independent searches, seeds @s..s+p-1@
  , bcThreshold     :: Int                    -- ^ threshold in percent, 0 (next ascent) .. 100 (steepest ascent)
  , bcAnnealing     :: Maybe (Double, Double) -- ^ @(T0, alpha)@ when simulated annealing is on
  , bcMaxIterations :: Int                    -- ^ termination guarantee
  } deriving (Eq, Show)

-- | The default search: seed @0@, population @8@, next ascent, no annealing,
-- at most @10000@ iterations.
defaultBunchConfig :: BunchConfig
defaultBunchConfig = BunchConfig
  { bcSeed = 0
  , bcPopulation = 8
  , bcThreshold = 0
  , bcAnnealing = Nothing
  , bcMaxIterations = 10000
  }

-- | One search from one seed.
data BunchRun = BunchRun
  { brSeed             :: Word64        -- ^ seed of this run
  , brStartMQ          :: Double        -- ^ MQ of the random start
  , brStartClusters    :: Int           -- ^ number of clusters at the start
  , brFinalMQ          :: Double        -- ^ MQ of the final partition
  , brFinalClusters    :: Int           -- ^ number of clusters at the end
  , brIntraFraction    :: Double        -- ^ internal edge weight divided by total weight
  , brEvaluations      :: Int           -- ^ candidates examined
  , brIterations       :: Int           -- ^ hill-climbing iterations
  , brAnnealingAccepts :: Int           -- ^ non-improving candidates accepted
  , brMQTrace          :: [Double]      -- ^ MQ after every iteration, oldest first
  , brPartition        :: Partition Int -- ^ final partition of file indices
  } deriving (Eq, Show)

-- | The population's runs and its best run (highest MQ, lowest seed on ties).
data BunchResult = BunchResult
  { bresBest :: BunchRun   -- ^ best run
  , bresRuns :: [BunchRun] -- ^ all runs, in seed order
  } deriving (Eq, Show)

-- ───────────────────────────────────────────────
-- Random partition and canonical output
-- ───────────────────────────────────────────────

-- | The paper's random start: a cluster count drawn uniformly from @1..n@,
-- then every file assigned uniformly to one of those clusters.
randomPartition :: Int -> Gen -> (VU.Vector Int, Gen)
randomPartition n g0
  | n <= 0 = (VU.empty, g0)
  | otherwise =
      let (k0, g1) = uniformInt n g0
          k = k0 + 1
          go 0 g acc = (VU.fromList (reverse acc), g)
          go i g acc =
            let (cluster, g') = uniformInt k g
            in go (i - 1 :: Int) g' (cluster : acc)
      in go n g1 []

-- | Clusters as ascending file lists, ordered by their smallest member.
canonicalPartition :: VU.Vector Int -> [[Int]]
canonicalPartition assignment =
  let grouped = Map.fromListWith (flip (++))
        [ (assignment VU.! i, [i]) | i <- [0 .. VU.length assignment - 1] ]
  in sortOn smallest (Map.elems grouped)
  where
    smallest [] = maxBound
    smallest (x : _) = x

-- | Assignment vector of a canonical partition: cluster @j@ is its position.
assignmentOf :: Int -> [[Int]] -> VU.Vector Int
assignmentOf n partitionLists =
  VU.replicate n 0 VU.//
    [ (i, j) | (j, cluster) <- zip [0 ..] partitionLists, i <- cluster ]

-- ───────────────────────────────────────────────
-- Search state
-- ───────────────────────────────────────────────

-- | Mutable search state. Cluster identifiers live in @[0, n)@; a cluster is
-- live while its size is positive. The live and free identifiers are kept in
-- ascending sets so that candidate order and tie-breaking are canonical.
data SearchState s = SearchState
  { ssAssign  :: VUM.MVector s Int
  , ssMu      :: VUM.MVector s Double
  , ssExt     :: VUM.MVector s Double
  , ssSize    :: VUM.MVector s Int
  , ssLive    :: STRef s (Set.Set Int)
  , ssFree    :: STRef s (Set.Set Int)
  , ssMQ      :: STRef s Double
  , ssEvals   :: STRef s Int
  , ssGen     :: STRef s Gen
  , ssTemp    :: STRef s Double
  , ssAccepts :: STRef s Int
  }

-- | Build the state for an assignment, compressing its cluster identifiers to
-- @[0, k)@ in ascending order of first appearance by identifier.
initState :: FileGraph -> VU.Vector Int -> Gen -> Double -> ST s (SearchState s)
initState graph assignment0 gen t0 = do
  let n = fileCount graph
      distinct = Map.fromList [ (cluster, ()) | cluster <- VU.toList assignment0 ]
      relabel = Map.fromList (zip (Map.keys distinct) [0 :: Int ..])
      k = Map.size distinct
      assignment = [ Map.findWithDefault 0 cluster relabel | cluster <- VU.toList assignment0 ]
  vectorAssignment <- VUM.replicate n 0
  forM_ (zip [0 ..] assignment) $ \(i, cluster) ->
    VUM.write vectorAssignment i cluster
  vectorMu <- VUM.replicate n 0
  vectorExt <- VUM.replicate n 0
  vectorSize <- VUM.replicate n 0
  forM_ assignment $ \cluster -> VUM.modify vectorSize (+ 1) cluster
  forM_ [0 .. VU.length (fgEdgeU graph) - 1] $ \e -> do
    let u = fgEdgeU graph VU.! e
        v = fgEdgeV graph VU.! e
        w = fgEdgeW graph VU.! e
    cu <- VUM.read vectorAssignment u
    cv <- VUM.read vectorAssignment v
    if cu == cv
      then VUM.modify vectorMu (+ w) cu
      else do
        VUM.modify vectorExt (+ w) cu
        VUM.modify vectorExt (+ w) cv
  mq0 <- sumCF vectorMu vectorExt n
  live <- newSTRef (Set.fromList [0 .. k - 1])
  free <- newSTRef (Set.fromList [k .. n - 1])
  mqRef <- newSTRef mq0
  evals <- newSTRef 0
  genRef <- newSTRef gen
  tRef <- newSTRef t0
  accRef <- newSTRef 0
  pure SearchState
    { ssAssign = vectorAssignment
    , ssMu = vectorMu
    , ssExt = vectorExt
    , ssSize = vectorSize
    , ssLive = live
    , ssFree = free
    , ssMQ = mqRef
    , ssEvals = evals
    , ssGen = genRef
    , ssTemp = tRef
    , ssAccepts = accRef
    }

-- | Sum of cluster factors over identifiers in ascending order; an empty
-- cluster has @mu = 0@ and factor @0@.
sumCF :: VUM.MVector s Double -> VUM.MVector s Double -> Int -> ST s Double
sumCF vectorMu vectorExt n = go 0 0
  where
    go i acc
      | i >= n = pure acc
      | otherwise = do
          mu <- VUM.read vectorMu i
          ext <- VUM.read vectorExt i
          go (i + 1) (acc + MQ.clusterFactor mu ext)

-- | Weight of a file's edges into cluster @a@, into cluster @b@, and
-- elsewhere.
neighbourWeights :: FileGraph -> SearchState s -> Int -> Int -> Int
                -> ST s (Double, Double, Double)
neighbourWeights graph state i a b = go 0 0 0 0
  where
    adjacent = fgAdj graph V.! i
    weights = fgAdjW graph V.! i
    lengthAdjacent = VU.length adjacent
    go index wA wB wOther
      | index >= lengthAdjacent = pure (wA, wB, wOther)
      | otherwise = do
          cluster <- VUM.read (ssAssign state) (adjacent VU.! index)
          let weight = weights VU.! index
          if cluster == a
            then go (index + 1) (wA + weight) wB wOther
            else if cluster == b
              then go (index + 1) wA (wB + weight) wOther
              else go (index + 1) wA wB (wOther + weight)

-- | Effect of moving file @i@ from cluster @a@ to cluster @b@: the new
-- @(mu, ext)@ of both clusters and the change in MQ.
moveEffect :: FileGraph -> SearchState s -> Int -> Int -> Int
           -> ST s ((Double, Double), (Double, Double), Double)
moveEffect graph state i a b = do
  (wA, wB, wOther) <- neighbourWeights graph state i a b
  muA <- VUM.read (ssMu state) a
  exA <- VUM.read (ssExt state) a
  muB <- VUM.read (ssMu state) b
  exB <- VUM.read (ssExt state) b
  let muA' = muA - wA
      exA' = exA - (wB + wOther) + wA
      muB' = muB + wB
      exB' = exB - wB + (wA + wOther)
      delta = MQ.clusterFactor muA' exA' + MQ.clusterFactor muB' exB'
            - MQ.clusterFactor muA exA - MQ.clusterFactor muB exB
  pure ((muA', exA'), (muB', exB'), delta)

-- | Move file @i@ to cluster @b@ (any identifier in @[0, n)@, empty or not)
-- and return the change in MQ.
moveFile :: FileGraph -> SearchState s -> Int -> Int -> ST s Double
moveFile graph state i b = do
  a <- VUM.read (ssAssign state) i
  if a == b
    then pure 0
    else do
      ((muA', exA'), (muB', exB'), delta) <- moveEffect graph state i a b
      VUM.write (ssMu state) a muA'
      VUM.write (ssExt state) a exA'
      VUM.write (ssMu state) b muB'
      VUM.write (ssExt state) b exB'
      VUM.write (ssAssign state) i b
      sizeA <- VUM.read (ssSize state) a
      sizeB <- VUM.read (ssSize state) b
      VUM.write (ssSize state) a (sizeA - 1)
      VUM.write (ssSize state) b (sizeB + 1)
      when (sizeA == 1) $ do
        modifySTRef' (ssLive state) (Set.delete a)
        modifySTRef' (ssFree state) (Set.insert a)
      when (sizeB == 0) $ do
        modifySTRef' (ssLive state) (Set.insert b)
        modifySTRef' (ssFree state) (Set.delete b)
      modifySTRef' (ssMQ state) (+ delta)
      pure delta

-- ───────────────────────────────────────────────
-- Candidates
-- ───────────────────────────────────────────────

data Candidate
  = MoveTo Int Int        -- ^ file, target live cluster
  | NewSingleton Int      -- ^ file to the smallest free identifier
  | Block Int Int         -- ^ edge @(u, v)@ to a new two-file cluster
  deriving (Eq, Show)

-- | All candidates of the current partition in canonical order.
candidates :: FileGraph -> SearchState s -> ST s [Candidate]
candidates graph state = do
  live <- readSTRef (ssLive state)
  free <- readSTRef (ssFree state)
  let n = fileCount graph
      liveList = Set.toAscList live
  perFile <- mapM (\i -> do
      a <- VUM.read (ssAssign state) i
      sizeA <- VUM.read (ssSize state) a
      let moves = [ MoveTo i c | c <- liveList, c /= a ]
          single = [ NewSingleton i | sizeA > 1, not (Set.null free) ]
      pure (moves ++ single)) [0 .. n - 1]
  blocks <- if Set.null free
    then pure []
    else fmap concat $ mapM (\e -> do
      let u = fgEdgeU graph VU.! e
          v = fgEdgeV graph VU.! e
      au <- VUM.read (ssAssign state) u
      av <- VUM.read (ssAssign state) v
      sizeAU <- VUM.read (ssSize state) au
      pure [ Block u v | not (au == av && sizeAU == 2) ])
      [0 .. VU.length (fgEdgeU graph) - 1]
  pure (concat perFile ++ blocks)

-- | Apply a candidate; return the change in MQ and the action that reverts it.
applyCandidate :: FileGraph -> SearchState s -> Candidate
               -> ST s (Double, ST s ())
applyCandidate graph state candidate = case candidate of
  MoveTo i c -> do
    a <- VUM.read (ssAssign state) i
    d <- moveFile graph state i c
    pure (d, () <$ moveFile graph state i a)
  NewSingleton i -> do
    a <- VUM.read (ssAssign state) i
    f <- Set.findMin <$> readSTRef (ssFree state)
    d <- moveFile graph state i f
    pure (d, () <$ moveFile graph state i a)
  Block u v -> do
    au <- VUM.read (ssAssign state) u
    av <- VUM.read (ssAssign state) v
    f <- Set.findMin <$> readSTRef (ssFree state)
    d1 <- moveFile graph state u f
    d2 <- moveFile graph state v f
    pure (d1 + d2, do
      _ <- moveFile graph state v av
      _ <- moveFile graph state u au
      pure ())

-- | Strict improvement, above floating-point noise.
improves :: Double -> Bool
improves delta = delta > 1e-12

-- | One hill-climbing iteration. Returns whether the partition changed.
iteration :: FileGraph -> BunchConfig -> SearchState s -> ST s Bool
iteration graph config state = do
  candidatesFound <- candidates graph state
  let total = length candidatesFound
      minExamine = (bcThreshold config * total + 99) `div` 100
  go minExamine candidatesFound (0 :: Int) Nothing
  where
    bump = modifySTRef' (ssEvals state) (+ 1)

    better candidate delta Nothing = Just (candidate, delta)
    better candidate delta (Just (current, currentDelta)) =
      if delta > currentDelta
        then Just (candidate, delta)
        else Just (current, currentDelta)

    applyBest Nothing = pure False
    applyBest (Just (candidate, _)) = do
      _ <- applyCandidate graph state candidate
      pure True

    anneal delta = case bcAnnealing config of
      Nothing -> pure False
      Just (_, alpha) -> do
        temperature <- readSTRef (ssTemp state)
        generator <- readSTRef (ssGen state)
        let (draw, generator') = uniformDouble generator
            probability = if temperature <= 0 then 0 else exp (delta / temperature)
        writeSTRef (ssGen state) generator'
        writeSTRef (ssTemp state) (alpha * temperature)
        if draw < probability
          then modifySTRef' (ssAccepts state) (+ 1) >> pure True
          else pure False

    go _ [] _ best = applyBest best
    go minExamine' (candidate : rest) index best = do
      bump
      (delta, revert) <- applyCandidate graph state candidate
      if improves delta
        then
          if bcThreshold config == 0
            then pure True
            else do
              revert
              let best' = better candidate delta best
              if index + 1 >= minExamine'
                then applyBest best'
                else go minExamine' rest (index + 1) best'
        else if delta < 0
          then do
            accepted <- anneal delta
            if accepted
              then pure True
              else revert >> go minExamine' rest (index + 1) best
          else revert >> go minExamine' rest (index + 1) best

-- ───────────────────────────────────────────────
-- Runs
-- ───────────────────────────────────────────────

-- | Search from a given start assignment. The seed only feeds the annealing
-- draws. Cluster identifiers in the assignment may be arbitrary non-negative
-- integers.
bunchSearchFrom :: BunchConfig -> Word64 -> VU.Vector Int -> FileGraph -> BunchRun
bunchSearchFrom config seed assignment0 graph = runST $ do
  let t0 = maybe 0 fst (bcAnnealing config)
  state <- initState graph assignment0 (mkGen seed) t0
  startMQ <- readSTRef (ssMQ state)
  startK <- Set.size <$> readSTRef (ssLive state)
  let loop iterations trace
        | iterations >= bcMaxIterations config = pure (iterations, trace)
        | otherwise = do
            changed <- iteration graph config state
            mq <- readSTRef (ssMQ state)
            if changed
              then loop (iterations + 1) (mq : trace)
              else pure (iterations, trace)
  (iterations, trace) <- loop 0 []
  finalK <- Set.size <$> readSTRef (ssLive state)
  evaluations <- readSTRef (ssEvals state)
  accepts <- readSTRef (ssAccepts state)
  assignment <- VU.freeze (ssAssign state)
  -- Recompute from the canonical partition so equal partitions report
  -- bit-identical MQ and the lowest seed wins ties.
  let partitionLists = canonicalPartition assignment
      canonical = assignmentOf (fileCount graph) partitionLists
      totalW = totalWeight graph
      intra = intraOfAssignment graph canonical
  pure BunchRun
    { brSeed = seed
    , brStartMQ = startMQ
    , brStartClusters = startK
    , brFinalMQ = mqOfAssignment graph canonical
    , brFinalClusters = finalK
    , brIntraFraction = if totalW <= 0 then 0 else intra / totalW
    , brEvaluations = evaluations
    , brIterations = iterations
    , brAnnealingAccepts = accepts
    , brMQTrace = reverse trace
    , brPartition = fromGroups partitionLists
    }

-- | One search from one seed: the paper's random start, then hill climbing.
bunchSearch :: BunchConfig -> Word64 -> FileGraph -> BunchRun
bunchSearch config seed graph =
  let (assignment0, _) = randomPartition (fileCount graph) (mkGen seed)
  in bunchSearchFrom config seed assignment0 graph

-- | The population: seeds @bcSeed .. bcSeed + bcPopulation - 1@; the best run
-- has the highest MQ, the lowest seed on ties.
bunchCluster :: BunchConfig -> FileGraph -> BunchResult
bunchCluster config graph =
  let p = max 1 (bcPopulation config)
      runs = [ bunchSearch config (bcSeed config + fromIntegral i) graph
             | i <- [0 .. p - 1] ]
      pick best run =
        if brFinalMQ run > brFinalMQ best then run else best
  in case runs of
       [] -> error "graph-clustering: empty population"
       (r0 : rs) -> BunchResult { bresBest = foldl pick r0 rs, bresRuns = runs }

-- ───────────────────────────────────────────────
-- Scoring helpers
-- ───────────────────────────────────────────────

-- | MQ of an assignment recomputed from scratch. This is the reference for
-- the incremental path.
mqOfAssignment :: FileGraph -> VU.Vector Int -> Double
mqOfAssignment graph assignment =
  MQ.mqStateValue (MQ.initialMQState graph (partitionOfVector assignment))

-- | Intra-edge weight of an assignment.
intraOfAssignment :: FileGraph -> VU.Vector Int -> Double
intraOfAssignment graph assignment =
  let result = MQ.mqStateResult
        (MQ.initialMQState graph (partitionOfVector assignment))
  in MQ.mqIntraFraction result * MQ.mqTotalWeight result

-- | Apply single-file moves in order and report the incrementally maintained
-- MQ after each one. Target identifiers must lie in @[0, n)@.
replayMoves :: FileGraph -> VU.Vector Int -> [(Int, Int)] -> [Double]
replayMoves graph assignment0 moves =
  go (MQ.initialMQState graph (partitionOfVector assignment0)) moves
  where
    go _ [] = []
    go state ((i, target) : rest) =
      let (state', _) = MQ.moveFile graph state i (mkClusterId target)
      in MQ.mqStateValue state' : go state' rest

partitionOfVector :: VU.Vector Int -> Partition Int
partitionOfVector assignment =
  fromAssignment (Map.fromList (zip [0 ..] (VU.toList assignment)))

-- ───────────────────────────────────────────────
-- Large graphs: split and refine
-- ───────────────────────────────────────────────

-- | Result of 'bunchClusterPartitioned'.
data PartitionedResult = PartitionedResult
  { prPartition :: Partition Int -- ^ clusters over the whole graph
  , prRuns      :: [Int]         -- ^ file count of each search run
  , prMoves     :: Int           -- ^ moves applied by the global refinement
  , prPasses    :: Int           -- ^ refinement passes
  , prMQ        :: Double        -- ^ MQ of 'prPartition'
  } deriving (Eq, Show)

-- | Pass cap of 'refinePartition'.
maxRefinePasses :: Int
maxRefinePasses = 50

-- | Bunch on a large graph. Up to @maxPerRun@ files, one population search.
-- Above that, one population search per directory sub-tree of at most
-- @maxPerRun@ files ('splitBySubtree'). Either way the result is then refined
-- over the whole graph.
bunchClusterPartitioned :: Int -> BunchConfig -> FileGraph -> PartitionedResult
bunchClusterPartitioned maxPerRun config graph
  | n == 0 = PartitionedResult (fromGroups []) [] 0 0 0
  | otherwise =
      let (assignment1, moves, passes) = refinePartition graph assignment0
          partitionLists = canonicalPartition assignment1
      in PartitionedResult
           { prPartition = fromGroups partitionLists
           , prRuns = map length chunks
           , prMoves = moves
           , prPasses = passes
           , prMQ = mqOfAssignment graph (assignmentOf n partitionLists)
           }
  where
    n = fileCount graph
    chunks
      | n <= max 1 maxPerRun = [[0 .. n - 1]]
      | otherwise = splitBySubtree maxPerRun (V.toList (fgFiles graph))
    assignment0 =
      VU.replicate n 0 VU.// concat (offsetClusters 0 (map chunkClusters chunks))

    offsetClusters _ [] = []
    offsetClusters offset (clustersOfChunk : rest) =
      [ (i, offset + j) | (j, cluster) <- zip [0 ..] clustersOfChunk, i <- cluster ]
        : offsetClusters (offset + length clustersOfChunk) rest

    chunkClusters indices =
      let local = Map.fromList (zip indices [0 :: Int ..])
          global = V.fromList indices
          sub = fromWeightedEdges
            (map (fgFiles graph V.!) indices)
            [ ((localU, localV), fgEdgeW graph VU.! e)
            | e <- [0 .. VU.length (fgEdgeU graph) - 1]
            , Just localU <- [Map.lookup (fgEdgeU graph VU.! e) local]
            , Just localV <- [Map.lookup (fgEdgeV graph VU.! e) local] ]
          clusters
            | VU.length (fgEdgeU sub) == 0 = [ [i] | i <- [0 .. length indices - 1] ]
            | otherwise = groups (brPartition (bresBest (bunchCluster config sub)))
      in [ map (global V.!) cluster | cluster <- clusters ]

-- | Split files (given in ascending path order; the result holds their
-- indices) into directory sub-trees of at most @maxN@ files. A group above
-- @maxN@ splits by its next directory component; sibling groups smaller than
-- @maxN / 10@ are pooled; a group whose files all sit in one directory is cut
-- into consecutive chunks. Chunks are returned in ascending order of their
-- smallest index.
splitBySubtree :: Int -> [FilePath] -> [[Int]]
splitBySubtree _ [] = []
splitBySubtree maxN0 paths = sortOn minIndex (go 0 items)
  where
    maxN = max 1 maxN0
    items = zip [0 :: Int ..] (map directoryParts paths)
    threshold = max 1 (maxN `div` 10)
    minIndex [] = maxBound
    minIndex xs = minimum xs

    go :: Int -> [(Int, [String])] -> [[Int]]
    go depth group
      | length group <= maxN = [map fst group]
      | otherwise =
          let key (_, directories) = take (depth + 1) directories
              groupedGroups = Map.elems
                (Map.fromListWith (flip (++)) [ (key item, [item]) | item <- group ])
          in case groupedGroups of
               [only]
                 | all (\(_, directories) -> length directories <= depth + 1) only ->
                     cut only
                 | otherwise -> go (depth + 1) only
               _ ->
                 let (small, big) = partition ((< threshold) . length) groupedGroups
                     pooled = concat small
                 in concatMap (go (depth + 1)) big
                    ++ (if null pooled
                          then []
                          else if length pooled <= maxN
                            then [map fst pooled]
                            else cut pooled)

    cut group = chunksOfN maxN (map fst (sortOn fst group))

    chunksOfN _ [] = []
    chunksOfN size xs =
      let (front, back) = splitAt size xs
      in front : chunksOfN size back

    directoryParts path = case splitOnSlash path of
      [] -> []
      parts -> init parts

    splitOnSlash s = case break (== '/') s of
      (part, []) -> [part]
      (part, _ : rest) -> part : splitOnSlash rest

-- | Global refinement over the whole graph: next ascent over files in
-- ascending index (path) order. Each file may move to a cluster holding one of
-- its neighbours; the best strictly improving move is applied, earliest
-- cluster identifier on ties. Passes repeat until one applies no move or
-- 'maxRefinePasses' is reached. Every applied move strictly increases MQ.
refinePartition :: FileGraph -> VU.Vector Int -> (VU.Vector Int, Int, Int)
refinePartition graph assignment0
  | n == 0 = (assignment0, 0, 0)
  | otherwise = runST $ do
      state <- initState graph assignment0 (mkGen 0) 0
      let pass p total
            | p > maxRefinePasses = finish state total maxRefinePasses
            | otherwise = do
                moved <- foldM (\acc i -> do
                            maybeTarget <- bestMove state i
                            case maybeTarget of
                              Nothing -> pure acc
                              Just target -> do
                                _ <- moveFile graph state i target
                                pure (acc + 1)) 0 [0 .. n - 1]
                if moved == 0 then finish state total p else pass (p + 1) (total + moved)
      pass 1 0
  where
    n = fileCount graph
    finish state total passes = do
      assignment <- VU.freeze (ssAssign state)
      pure (assignment, total, passes)

    bestMove state i = do
      a <- VUM.read (ssAssign state) i
      let adjacent = fgAdj graph V.! i
      clusters <- mapM (VUM.read (ssAssign state)) (VU.toList adjacent)
      let targets = Set.toAscList (Set.delete a (Set.fromList clusters))
      foldM (\best target -> do
                (_, _, delta) <- moveEffect graph state i a target
                pure $ if improves delta && maybe True ((delta >) . snd) best
                  then Just (target, delta)
                  else best)
            Nothing targets
        >>= pure . fmap fst
