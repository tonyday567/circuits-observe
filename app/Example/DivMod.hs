{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}

-- | example-divmod ⟜ integer division as a traced loop.
--
-- Card ⟜ ~/coffee/loom/circuit-examples.md §example 3 (restart wave, 6 Nov 2026).
--
-- Quotient and remainder by repeated subtraction: the smallest computation whose
-- loop carries two wires and whose exit is a real boundary. The loop is the
-- library's 'Knot' at the cocartesian tensor — one iteration, @Left@ feeds the
-- channel back, @Right@ exits — so the only thing this example adds is the wire
-- pair and an asymmetric oracle.
--
-- Default run ⟜ witness. Every @(a, b)@ in @[0..200] × [1..20]@ must equal
-- @divMod a b@, and the multiples of the divisor are reported separately
-- because they are the only inputs that see the @<=@ mutant. @--mutant@ plants
-- a defect that must make the witness fail; @--measure@ times the loop against
-- a hand-written recursion in the same language.
module Main (main) where

import Circuit.Syntax (run)
import Circuit.Trace (Knot (..))
import Control.Exception (evaluate)
import Control.Monad (forM_, unless)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

-- | One iteration over the cocartesian tensor: @'Knot' 'Either' (->)@. The
-- alias is spelled here rather than imported so the example reads as the card's
-- own type, @Knot Either (->) (Int, Int) (Int, Int)@.
type Iteration = Knot Either (->)

-- ---------------------------------------------------------------------------
-- the loop
-- ---------------------------------------------------------------------------

data Mutant = NoMutant | Transposed | LessOrEqual
  deriving (Eq, Show)

-- | The channel carries the divisor alongside the quotient and remainder, which
-- is the whole of the shape: the divisor is the one value the step needs that
-- is neither the accumulator nor the input, and a pair wire alone would have to
-- re-read it from somewhere.
divLoop :: Mutant -> Iteration (Int, Int) (Int, Int)
divLoop m = Knot step
  where
    step :: Either (Int, Int, Int) (Int, Int) -> Either (Int, Int, Int) (Int, Int)
    step = \case
      Right (a, b)
        | a < b -> Right (finish 0 a)
        | otherwise -> Left (b, 1, a - b)
      Left (b, q, r)
        | exits r b -> Right (finish q r)
        | otherwise -> Left (b, q + 1, r - b)

    -- the exit test: @r < b@ is the boundary, @r <= b@ is the off-by-one
    exits r b = case m of
      LessOrEqual -> r <= b
      _ -> r < b

    -- the output pair: transposed is the asymmetric catch
    finish q r = case m of
      Transposed -> (r, q)
      _ -> (q, r)

-- | The ordinary spelling, for the cost arm and for a second opinion that does
-- not share the loop's shape.
recDivMod :: Int -> Int -> (Int, Int)
recDivMod a b = go a 0
  where
    go !r !q = if r < b then (q, r) else go (r - b) (q + 1)

-- ---------------------------------------------------------------------------
-- the witness
-- ---------------------------------------------------------------------------

sweep :: [(Int, Int)]
sweep = [(a, b) | a <- [0 .. 200], b <- [1 .. 20]]

-- | The multiples of the divisor: the only inputs on which @<=@ for @<@ is
-- visible, so they are checked and counted as their own set rather than left
-- inside the range.
multiples :: [(Int, Int)]
multiples = [(k * b, b) | b <- [1 .. 20], k <- [0 .. 10]]

check :: Mutant -> [(Int, Int)] -> [(Int, Int, (Int, Int), (Int, Int))]
check m = mapMaybeBad
  where
    mapMaybeBad xs = [(a, b, got, want) | (a, b) <- xs, let got = run (divLoop m) (a, b), let want = divMod a b, got /= want]

witness :: Mutant -> IO ()
witness m = do
  let allCases = check m sweep
      multCases = check m multiples
  report "sweep" (length sweep) allCases
  report "multiples" (length multiples) multCases
  -- the second opinion: the recursion must agree with divMod before its cost
  -- can be used as a baseline
  let recBad = [(a, b, recDivMod a b, divMod a b) | (a, b) <- sweep, recDivMod a b /= divMod a b]
  unless (null recBad) $ do
    hPutStrLn stderr ("🔴 the recursion disagrees with divMod on " <> show (length recBad) <> " cases")
    exitFailure
  if null allCases && null multCases
    then putStrLn (printf "🟢 %s: %d sweep cases and %d multiples equal divMod" (show m) (length sweep) (length multiples)) >> exitSuccess
    else do
      hPutStrLn stderr (printf "🔴 %s: %d failures in the sweep, %d in the multiples" (show m) (length allCases) (length multCases))
      mapM_ (\(name, xs) -> unless (null xs) do hPutStrLn stderr ("  " <> name) >> mapM_ showBad (take 3 xs)) [("sweep", allCases), ("multiples", multCases)]
      exitFailure
  where
    showBad (a, b, got, want) = hPutStrLn stderr (printf "    divMod %d %d: got %s want %s" a b (show got) (show want))

report :: String -> Int -> [(Int, Int, (Int, Int), (Int, Int))] -> IO ()
report name total bad =
  printf "%-10s\t%6d cases\t%4d failing\n" name total (length bad)

-- ---------------------------------------------------------------------------
-- cost: per iteration, against a recursion in the same language
-- ---------------------------------------------------------------------------

timeIt :: IO a -> IO (Integer, a)
timeIt act = do
  t0 <- getCPUTime
  r <- act
  t1 <- getCPUTime
  pure (t1 - t0, r)

-- | Iterations each spelling performs on one input: the loop runs its body once
-- per subtraction plus the entering step, and the recursion calls @go@ the same
-- number of times.
iterations :: (Int, Int) -> Int
iterations (a, b) = a `div` b + 1

measure :: IO ()
measure = do
  let cases = sweep
      totalIterations = sum (map iterations cases)
      -- each sample drops one case, so no two samples can share a thunk; the
      -- two arms are timed back to back inside a sample so machine load cannot
      -- favour one by landing on the other's window
      loopArm i = evaluate (sum [uncurry (+) (run (divLoop NoMutant) (a, b)) | (a, b) <- drop i cases])
      recArm i = evaluate (sum [uncurry (+) (recDivMod a b) | (a, b) <- drop i cases])
  printf "cases\t%d\titerations\t%d\n" (length cases) totalIterations
  pairs <-
    mapM
      ( \i -> do
          (l, _) <- timeIt (loopArm i)
          (r, _) <- timeIt (recArm i)
          pure (l, r)
      )
      [0 .. 4]
  let loops = [fst p | p <- pairs]
      recs = [snd p | p <- pairs]
      nsPer ps = fromIntegral (minimum ps) / 1000 / fromIntegral totalIterations :: Double
      perLoop = nsPer loops
      perRec = nsPer recs
      -- the per-sample ratio, so a single bad sample cannot set the answer
      ratios = [fromIntegral l / fromIntegral r :: Double | (l, r) <- pairs, r > 0]
  printf "%-10s\t%10.3f ms\t%8.1f ns/iteration\n" "loop" (fromIntegral (minimum loops) / 1e9 :: Double) perLoop
  printf "%-10s\t%10.3f ms\t%8.1f ns/iteration\n" "recursion" (fromIntegral (minimum recs) / 1e9 :: Double) perRec
  printf "ratio\t%.2fx (per-sample %.2f..%.2f)\n" (perLoop / perRec) (minimum ratios) (maximum ratios)

-- ---------------------------------------------------------------------------
-- main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--measure"] -> measure
    ["--mutant", "transposed"] -> witness Transposed
    ["--mutant", "le"] -> witness LessOrEqual
    [] -> witness NoMutant
    _ -> hPutStrLn stderr "usage: example-divmod [--mutant transposed|le] [--measure]" >> exitFailure
