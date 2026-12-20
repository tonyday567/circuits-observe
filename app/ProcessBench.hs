-- | Benchmark Mealy-style state threading against a hand-rolled fold.
--
-- A Mealy machine is a stateful step @(s, a) -> (s, b)@. We model it locally
-- as a 'FreeTrace (,) (->)' so we do not need the parser dependency, and compare
-- running a composed circuit over a list with a direct strict fold.
module Main where

import Circuit.Category (Category, id, (.))
import Circuit.Syntax (Syntax (Lift), eval)
import Circuit.Trace (FreeTrace)
import PerfCircuits.Helpers (benchBoth, report)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Local Mealy machine
-- ---------------------------------------------------------------------------

-- | A Mealy machine with explicit state, expressed as a FreeTrace.
newtype MealyC s a b = MealyC {unMealyC :: FreeTrace (,) (->) (s, a) (s, b)}

instance Category (MealyC s) where
  id = MealyC id
  MealyC f . MealyC g = MealyC (f . g)

-- | Build a single-step Mealy machine.
fromStep :: (s -> a -> s) -> (s -> b) -> MealyC s a b
fromStep step extract = MealyC $ Lift $ \(s, a) -> let s' = step s a in (s', extract s')

-- | Run a Mealy machine over a list, producing the final output.
foldC :: MealyC s a b -> s -> [a] -> b
foldC (MealyC c) s0 as =
  let f = eval c
   in case as of
        [] -> error "foldC: empty list"
        (a : as') -> snd $ foldl (\(s, _) a' -> f (s, a')) (f (s0, a)) as'

-- | Hand-rolled strict fold equivalent.
foldDirect :: (s -> a -> s) -> (s -> b) -> s -> [a] -> b
foldDirect step extract s0 as =
  case as of
    [] -> error "foldDirect: empty list"
    (a : as') -> extract $ foldl' step (step s0 a) as'

-- ---------------------------------------------------------------------------
-- Workload: running sum and count -> average
-- ---------------------------------------------------------------------------

avgStep :: MealyC (Double, Int) Double Double
avgStep = fromStep step extract
  where
    step (s, c) x = (s + x, c + 1)
    extract (s, c) = if c == 0 then 0 else s / fromIntegral c

inputs :: [Double]
inputs = [1 .. 100000]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn $ "mealy benchmark: running average over " <> show (length inputs) <> " inputs"
  let s0 = (0, 0) :: (Double, Int)
  (_, wsC) <- benchBoth (foldC avgStep s0) inputs
  report "MealyC (FreeTrace)         " wsC
  (_, wsD) <- benchBoth (foldDirect step extract s0) inputs
  report "hand-rolled strict fold   " wsD
  where
    step (s, c) x = (s + x, c + 1) :: (Double, Int)
    extract (s, c) = if c == 0 then 0 else s / fromIntegral c
