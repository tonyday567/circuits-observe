-- | Compare Free, Trace, and Hyper construction and execution.
--
-- The three encodings represent the same computation:
--   * 'Free (->)'   — free category (inductive, no loops).
--   * 'Trace (,) (->)' — free traced category (adds 'Knot').
--   * 'Hyper'       — final coinductive encoding.
--
-- We measure both the cost of building a large chain and the cost of
-- executing it once.
module Main where

import Circuit hiding (eval)
import Circuit.Category (id, (.))
import Circuit.Hyper (lift)
import Circuit.Layer (Free (..))
import Circuit.Syntax (eval)
import PerfCircuits.Helpers (benchBoth, report)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Construction helpers
-- ---------------------------------------------------------------------------

buildFree :: [Int] -> Free (->) Int Int
buildFree = foldr (\i c -> Lift (+ i) . c) id

buildTrace :: [Int] -> Trace (,) (->) Int Int
buildTrace = foldr (\i c -> base (+ i) . c) id

buildHyper :: [Int] -> Hyper Int Int
buildHyper = foldr (\i c -> lift (+ i) . c) id

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let n = 10000
      offsets = [1 .. n] :: [Int]
      seedVal = 0 :: Int

  putStrLn $ "free-vs-hyper benchmark: chain of " <> show n <> " additions"

  -- Construction + execution bundled together.
  (_, ws1) <- benchBoth (\is -> run (buildFree is) seedVal) offsets
  report "Free (->) build + run       " ws1

  (_, ws2) <- benchBoth (\is -> eval (buildTrace is) seedVal) offsets
  report "Trace (,) build + run       " ws2

  (_, ws3) <- benchBoth (\is -> observe (buildHyper is) seedVal) offsets
  report "Hyper build + observe       " ws3

  -- Pre-built execution only.
  let f = buildFree offsets
      t = buildTrace offsets
      h = buildHyper offsets

  (_, ws4) <- benchBoth (run f) seedVal
  report "Free prebuilt run           " ws4

  (_, ws5) <- benchBoth (eval t) seedVal
  report "Trace prebuilt run          " ws5

  (_, ws6) <- benchBoth (observe h) seedVal
  report "Hyper prebuilt observe      " ws6

  (_, ws7) <- benchBoth (observe (encode t)) seedVal
  report "Trace -> encode -> observe  " ws7
