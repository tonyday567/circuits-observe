-- | Compare Free, FreeTrace, and Hyper construction and execution.
--
-- The three encodings represent the same computation:
--   * 'Free (->)'   — free category (inductive, no loops).
--   * 'FreeTrace (,) (->)' — free traced category (adds 'Knot').
--   * 'Hyper'       — final coinductive encoding.
--
-- We measure both the cost of building a large chain and the cost of
-- executing it once.
module Main where

import Circuit.Category (id, (.))
import Circuit.Hyper (Hyper, encode, lift, observe)
import Circuit.Syntax (Free (..), Layer (..), Syntax (Lift), eval)
import Circuit.Trace (FreeTrace)
import PerfCircuits.Helpers (benchBoth, report)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Construction helpers
-- ---------------------------------------------------------------------------

buildFree :: [Int] -> Free (->) Int Int
buildFree = foldr (\i c -> FreeLift (+ i) . c) id

buildTrace :: [Int] -> FreeTrace (,) (->) Int Int
buildTrace = foldr (\i c -> Lift (+ i) . c) id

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
  report "FreeTrace (,) build + run    " ws2

  (_, ws3) <- benchBoth (\is -> observe (buildHyper is) seedVal) offsets
  report "Hyper build + observe       " ws3

  -- Pre-built execution only.
  let f = buildFree offsets
      t = buildTrace offsets
      h = buildHyper offsets

  (_, ws4) <- benchBoth (run f) seedVal
  report "Free prebuilt run           " ws4

  (_, ws5) <- benchBoth (eval t) seedVal
  report "FreeTrace prebuilt run       " ws5

  (_, ws6) <- benchBoth (observe h) seedVal
  report "Hyper prebuilt observe      " ws6

  (_, ws7) <- benchBoth (observe (encode t)) seedVal
  report "FreeTrace -> encode -> observe " ws7
