{-# LANGUAGE ImportQualifiedPost #-}

-- | example-count-law ⟜ the graduation row for example 1.
--
-- Card ⟜ ~/coffee/loom/circuit-examples.md §example 1, graduation step
-- (task 60). The claim the parcel could only witness on a corpus is stated here
-- on a literal small enough to check by eye: every net shape for the counting
-- machine agrees with the others, and all of them agree with a count taken
-- without the machine at all.
--
-- Two limbs, because three shapes agreeing can be three shapes agreeing on a
-- wrong answer:
--
--   1. each shape's rendered counts equal an independent 'Data.Map' tally of the
--      literal — the limb that fires when the channel is wrong for every shape;
--   2. every pair of shapes is equal to every other — the limb that fires when
--      the shapes differ from each other.
--
-- @--mutant union@ is the parcel's named counterexample (@M.union@ where
-- @M.unionWith (<>)@ belongs) and it must turn the row red; @--mutant keyshard@
-- is the shard's key/shape confusion and must turn it red differently. A row
-- that cannot go red is a decoration, so the mutants are part of the row rather
-- than a test beside it.
--
-- The price of the row is the price the card recorded: it runs from @cabal run@
-- rather than in the haddock, and it carries the same four local bimonoid
-- instances the example already carries.
module Main (main) where

import Data.Map.Strict qualified as Map
import Example.Count (Mutant (..), Shape (..), countWith, render)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import Text.Printf (printf)

-- | Three tokens, and the repetitions are placed so a shape that drops or
-- doubles a wire cannot coincide with a correct one.
literal :: [String]
literal = ["a", "b", "a"]

-- | The same counts without the machine: a fold over the literal, rendered in
-- the format 'render' prints, so the comparison is byte-level.
independent :: String
independent =
  concat
    [ printf "%4d %s\n" n k
    | (k, n) <- Map.toAscList (Map.fromListWith (+) [(t, 1 :: Int) | t <- literal])
    ]

shapes :: [Shape]
shapes = [LeftFold, Tree, Shard]

pairs :: [Shape] -> [(Shape, Shape)]
pairs xs = [(x, y) | (i, x) <- zip [0 :: Int ..] xs, y <- drop (i + 1) xs]

-- | Every row the law states, with its own name so a failure names what broke.
rows :: Mutant -> [(String, Bool)]
rows m =
  [ ("shape " ++ show s ++ " equals the independent count", render (countWith s m literal) == independent)
  | s <- shapes
  ]
    ++ [ ( "shapes " ++ show a ++ " and " ++ show b ++ " agree",
           countWith a m literal == countWith b m literal
         )
       | (a, b) <- pairs shapes
       ]

parseMutant :: [String] -> Either String Mutant
parseMutant [] = Right NoMutant
parseMutant ["--mutant", v] = case v of
  "none" -> Right NoMutant
  "union" -> Right Union
  "keyshard" -> Right KeyShard
  _ -> Left ("unknown mutant: " ++ v)
parseMutant _ = Left "usage: example-count-law [--mutant none|union|keyshard]"

run :: Mutant -> IO ()
run m = do
  printf "=== example 1 law ⟜ any two net shapes agree ===\n"
  printf "literal   %s\n" (show literal)
  printf "expected  %s" independent
  let rs = rows m
      failing = length (filter (not . snd) rs)
  mapM_ (\(name, ok) -> printf "  %s %s\n" (if ok then "PASS" else "FAIL") name) rs
  printf "  %d cases %d failing\n" (length rs) failing
  if failing == 0 then exitSuccess else exitFailure

main :: IO ()
main = do
  args <- getArgs
  case parseMutant args of
    Left err -> putStrLn ("🔴 " ++ err) >> exitFailure
    Right m -> run m
