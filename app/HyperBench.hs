-- | Benchmark the Hyper final encoding: construction, observation, and loop tying.
--
-- 'Hyper' is the coinductive counterpart to the inductive 'Trace'. This card
-- measures the cost of encoding a 'Trace' into 'Hyper', observing it back as a
-- function, and tying a self-referential loop with 'runHyper'.
module Main where

import Circuit hiding (base, eval)
import Circuit.Category (id, (.))
import Circuit.Syntax (eval)
import Circuit.Trace (base)
import PerfCircuits.Helpers (benchBoth, report)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Workload: a left-folded chain of additions
-- ---------------------------------------------------------------------------

-- | Build a long Trace (,) (->) from a list of offsets.
traceChain :: [Int] -> Trace (,) (->) Int Int
traceChain = foldr (\i c -> base (+ i) . c) id

-- | Build a long Hyper directly from a list of offsets.
hyperChain :: [Int] -> Hyper Int Int
hyperChain = foldr (\i c -> lift (+ i) . c) id

-- | Fibonacci stream encoded from a Trace lazy knot.
fibTrace :: Int -> Trace (,) (->) () [Int]
fibTrace n = yank $ base $ \ ~(prev, ()) ->
  let fibs = 1 : 2 : zipWith (+) prev (drop 1 prev)
   in (fibs, take n fibs)

-- | A trivial self-loop used to measure 'runHyper' knot-tying overhead.
runHyperConst :: Hyper Int Int
runHyperConst = HyperA $ const 42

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
  (_, ws1) <- benchBoth (eval t) input
  report "Trace (,) (->) chain        " ws1

  let h = encode t
  (_, ws2) <- benchBoth (observe h) input
  report "encode Trace -> Hyper       " ws2

  (_, ws3) <- benchBoth (observe (hyperChain offsets)) input
  report "direct Hyper chain          " ws3

  putStrLn "\nhyper benchmark: recursive stream and self-loop"
  (_, ws4) <- benchBoth (observe (encode (fibTrace 10000))) ()
  report "observe (encode fibTrace)   " ws4

  (_, ws5) <- benchBoth (const (runHyper runHyperConst)) ()
  report "runHyper constant loop      " ws5
