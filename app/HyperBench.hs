-- | Benchmark the Hyper final encoding: construction, observation, and loop tying.
--
-- 'Hyper' is the coinductive counterpart to the inductive 'Trace'. This card
-- measures the cost of encoding a 'Trace' into 'Hyper', observing it back as a
-- function, flattening it back to 'Trace', and tying a self-referential loop
-- with 'runHyper'.
module Main where

import Circuit
import Control.Category (id, (.))
import PerfCircuits.Helpers (benchBoth, report)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Workload: a left-folded chain of additions
-- ---------------------------------------------------------------------------

-- | Build a long Trace (,) (->) from a list of offsets.
traceChain :: [Int] -> Trace (,) (->) Int Int
traceChain = foldr (\i c -> Arr (+ i) . c) id

-- | Build a long Hyper directly from a list of offsets.
hyperChain :: [Int] -> Hyper Int Int
hyperChain = foldr (\i c -> lift (+ i) . c) id

-- | Fibonacci stream encoded from a Trace lazy knot.
fibTrace :: Int -> Trace (,) (->) () [Int]
fibTrace n = Knot $ \ ~(prev, ()) ->
  let fibs = 1 : 2 : zipWith (+) prev (drop 1 prev)
   in (fibs, take n fibs)

-- | A trivial self-loop used to measure 'runHyper' knot-tying overhead.
runHyperConst :: Hyper Int Int
runHyperConst = Hyper $ const 42

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let n = 10000
      offsets = [1 .. n] :: [Int]
      input = 0 :: Int

  putStrLn $ "hyper benchmark: chain of " <> show n <> " additions"

  let t = traceChain offsets
  (_, ws1) <- benchBoth (run t) input
  report "Trace (,) (->) chain        " ws1

  let h = encode t
  (_, ws2) <- benchBoth (observe h) input
  report "encode Trace -> Hyper       " ws2

  (_, ws3) <- benchBoth (observe (hyperChain offsets)) input
  report "direct Hyper chain          " ws3

  let flat = flatten h
  (_, ws4) <- benchBoth (run flat) input
  report "flatten Hyper -> Trace      " ws4

  putStrLn "\nhyper benchmark: recursive stream and self-loop"
  (_, ws5) <- benchBoth (observe (encode (fibTrace 10000))) ()
  report "observe (encode fibTrace)   " ws5

  (_, ws6) <- benchBoth (const (runHyper runHyperConst)) ()
  report "runHyper constant loop      " ws6
