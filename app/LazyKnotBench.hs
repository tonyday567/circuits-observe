-- | Benchmark the lazy @(,)@ knot: 'Trace' vs direct recursion.
--
-- The cartesian trace ties a self-referential thunk. This benchmark isolates
-- the cost of that knot-tying against a hand-written recursive equivalent.
module Main where

import Circuit hiding (base, eval)
import Circuit.Syntax (eval)
import Circuit.Trace (base)
import PerfCircuits.Helpers (benchBoth, report)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Fibonacci stream via lazy knot
-- ---------------------------------------------------------------------------

-- | Produce the first @n@ Fibonacci numbers using a 'Trace (,) (->)' knot.
fibCircuit :: Int -> Trace (,) (->) () [Int]
fibCircuit n =
  yank $
    base $
      \ ~(prev, ()) ->
        let fibs = 1 : 2 : zipWith (+) prev (drop 1 prev)
         in (fibs, take n fibs)

-- | Hand-written equivalent: an infinite stream tied with a recursive let.
fibDirect :: Int -> [Int]
fibDirect n = take n fibs
  where
    fibs = 1 : 2 : zipWith (+) fibs (drop 1 fibs)

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let n = 10000
  putStrLn $ "lazy-knot benchmark: first " <> show n <> " Fibonacci numbers"
  (_, wsKnot) <- benchBoth (eval . fibCircuit) n
  report "Trace (,) (->) knot" wsKnot
  (_, wsDirect) <- benchBoth fibDirect n
  report "direct recursive let" wsDirect
