{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ExistentialQuantification #-}

-- | example-reach ⟜ reachability over a real thread graph through the span equipment.
--
-- Card ⟜ ~/coffee/loom/circuit-examples.md §example 4 (restart wave, 6 Nov 2026).
--
-- Transitive closure is the fixed point of relational composition, and a 'Span'
-- is the library's relation-with-apex, so closure here is a bounded fold of
-- 'composeS' read back through 'pairs'. The corpus is the archive log's own
-- thread edges, pinned to a derived edge list so the witness does not move when
-- the log does.
--
-- Default run ⟜ witness. The closure must equal an independent BFS over the
-- same edges, and the depth at which it stabilises must equal the longest chain.
-- @--mutant@ stops one composition short, which is the deepest chain's last hop.
module Main (main) where

import Circuit.Span (Span (..), composeS, pairs)
import Control.Exception (evaluate)
import Control.Monad (unless, when)
import Data.List (foldl', nub, sort)
import Data.Maybe (fromMaybe, isNothing)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- the graph
-- ---------------------------------------------------------------------------

type Edge = (Int, Int)

parseEdges :: String -> [Edge]
parseEdges = map parse . filter (not . null) . lines
  where
    parse l = case break (== '\t') l of
      (a, '\t' : b) -> (read a, read b)
      _ -> error ("bad edge line: " <> l)

adjacency :: [Edge] -> [(Int, [Int])]
adjacency es =
  [ (n, [b | (a, b) <- es, a == n])
  | n <- sort (nub (concatMap (\(a, b) -> [a, b]) es))
  ]

-- | The edge list as the equipment's own value ⟜ apex = edges, boundary = its
-- two projections.
edgeSpan :: [Edge] -> Span Int Int
edgeSpan es = Span es fst snd

-- | Paths of exactly @k@ edges.
chain :: [Edge] -> Int -> [(Int, Int)]
chain es k = sort (nub (pairs (foldl1 composeS (replicate k (edgeSpan es)))))

-- | The closure, the union over every length up to @n@, and the length at which
-- the union stops growing — computed together so the depth is read rather than
-- searched for.
closure :: Int -> [Edge] -> ([(Int, Int)], Int)
closure limit es = go [] 1
  where
    go acc k
      | k > limit = (sort (nub acc), k - 1)
      | otherwise =
          let nxt = sort (nub (acc <> chain es k))
           in if nxt == sort (nub acc) then (nxt, k - 1) else go nxt (k + 1)

-- | The independent implementation: BFS from every node, collecting the pairs it
-- reaches. Shares the edge list and nothing else.
--
-- The seed matters. A BFS that marks its own source visited at distance 0 misses
-- the reflexive pair a node on a cycle has with itself, and this corpus has 21
-- such nodes — the first version of this function marked the source and the
-- closure was reported as 21 pairs too wide. Starting with an empty visited set
-- and the source's successors is what makes the two implementations compare the
-- same relation.
bfs :: [Edge] -> [(Int, Int)]
bfs es = sort (nub [(s, t) | (s, _) <- adjacency es, t <- reachable es s])

reachable :: [Edge] -> Int -> [Int]
reachable es s = go [b | (a, b) <- es, a == s] []
  where
    go [] _ = []
    go (x : rest) seen
      | x `elem` seen = go rest seen
      | otherwise = x : go (rest <> [b | (a, b) <- es, a == x]) (x : seen)

-- | The graph's diameter in edges: the greatest shortest-path length over all
-- sources, which is the depth at which the closure stops growing.
diameter :: [Edge] -> Int
diameter es = maximum (0 : [maxDist s | (s, _) <- adjacency es])
  where
    maxDist s = go [s] [s] 0
      where
        go frontier seen d =
          let next = nub [y | (a, y) <- es, a `elem` frontier, y `notElem` seen]
           in if null next then d else go next (seen <> next) (d + 1)

-- ---------------------------------------------------------------------------
-- witness
-- ---------------------------------------------------------------------------

run :: Maybe Int -> [Edge] -> IO ()
run mutantArg es = do
  let limit = diameter es
      k = fromMaybe (limit + 1) mutantArg
      (got, depth) = closure k es
      want = bfs es
      pairsOf = length got
  when (isNothing mutantArg) do
    printf "edges\t%d\tnodes\t%d\tpairs\t%d\tdepth\t%d\tdiameter\t%d\n" (length es) (length (adjacency es)) pairsOf depth limit
  if got == want
    then do
      putStrLn (printf "🟢 closure (%d pairs, depth %d of diameter %d) equals BFS" pairsOf depth limit)
      exitSuccess
    else do
      let missing = [p | p <- want, p `notElem` got]
          extra = [p | p <- got, p `notElem` want]
      hPutStrLn stderr (printf "🔴 closure differs from BFS: %d missing, %d extra" (length missing) (length extra))
      mapM_ (\p -> hPutStrLn stderr ("    missing " <> show p)) (take 5 missing)
      mapM_ (\p -> hPutStrLn stderr ("    extra   " <> show p)) (take 5 extra)
      exitFailure

-- ---------------------------------------------------------------------------
-- cost
-- ---------------------------------------------------------------------------

timeIt :: IO a -> IO (Integer, a)
timeIt act = do
  t0 <- getCPUTime
  r <- act
  t1 <- getCPUTime
  pure (t1 - t0, r)

measure :: [Edge] -> IO ()
measure es = do
  let limit = diameter es
      reps = 500 :: Int
      -- each sample drops one edge, so no two samples can share a thunk; the
      -- whole closure is repeated so the work clears the timer's resolution
      arm f i = evaluate (length (f (drop i es)))
      timed f i = do
        t0 <- getCPUTime
        mapM_ (\_ -> arm f i) [1 .. reps]
        t1 <- getCPUTime
        pure (t1 - t0)
  printf "edges\t%d\tdepth\t%d\treps\t%d\n" (length es) limit reps
  nsClosure <- minimum <$> mapM (timed (fst . closure (limit + 1))) [0 .. 4]
  nsBfs <- minimum <$> mapM (timed bfs) [0 .. 4]
  let per n = fromIntegral n / 1000 / fromIntegral reps :: Double
  printf "closure\t%10.1f ns/run\n" (per nsClosure)
  printf "bfs    \t%10.1f ns/run\n" (per nsBfs)
  printf "ratio\t%.2fx\n" (per nsClosure / per nsBfs)

main :: IO ()
main = do
  args <- getArgs
  body <- readFile "input/thread-edges.tsv"
  let es = parseEdges body
  case args of
    ["--measure"] -> measure es
    ["--mutant", v] -> case reads v of
      [(n, "")] -> run (Just n) es
      _ -> hPutStrLn stderr "usage: example-reach [--mutant N] [--measure]" >> exitFailure
    [] -> run Nothing es
    _ -> hPutStrLn stderr "usage: example-reach [--mutant N] [--measure]" >> exitFailure
