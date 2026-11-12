{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}

-- | example-tail ⟜ one tail loop in three spellings.
--
-- Card ⟜ ~/coffee/loom/faure.md §next witnesses, witness 1 (6 Nov 2026), and
-- [circuit-examples] for the wave the surrounding examples belong to.
--
-- The loop is Collatz's step count on a single wire: @n ↦ 3n+1@ for odd, @n/2@
-- for even, count the steps until @1@. It is the smallest loop whose step is a
-- conditional and whose exit is a real terminal condition, so the three
-- spellings differ only in how the loop is expressed:
--
--   * 'collatzDirect' — hand-written tail recursion, the reference.
--   * 'collatzUnfold' — @Circuit.Traced.unfold@ at the @Either@ grammar, which
--     the library defines as @trace (either g g)@: the codiagonal join.
--   * 'collatzKnot' — 'Knot' at the cocartesian tensor, run to completion: the
--     feedback wire named and the entry/exit boundary visible.
--
-- What the example is for is the comparison, not the arithmetic: two library
-- spellings of the same loop against the recursion a working programmer writes,
-- on the same input, at the same cost of reading. @--mutant@ plants a defect in
-- the step that must make the witness fail; @--measure@ times the three arms
-- back to back inside each sample.
module Main (main) where

import Circuit.Syntax (run)
import Circuit.Trace (Knot (..))
import Circuit.Traced (Unfold (..))
import Control.Exception (evaluate)
import Control.Monad (forM_, unless)
import Data.List (sort)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- the step, and the one defect a reader should expect to find
-- ---------------------------------------------------------------------------

-- | The mutant slips one spelling rather than the shared step, because the
-- three arms all call the same step: a defect there moves all three together
-- and the comparison cannot see it. That is the witness's boundary, and the
-- mutant is chosen to land inside it.
data Mutant = NoMutant | UnfoldSlip | KnotSlip
  deriving (Eq, Show)

-- | One Collatz step, with no defect in it: see 'Mutant' for why.
--
-- Two earlier attempts are worth recording because both were vacuous. @3n-1@
-- instead of @3n+1@ diverges (@-1 -> -4 -> -2 -> -1@), so the witness hangs
-- rather than failing — a mutant that does not terminate is a timeout, not a
-- falsifier. @(n+1) div 2@ for even @n@ is arithmetically identical to @n div 2@
-- and changed nothing at all. A mutation has to be checked against the fixture.
stepC :: Int -> Int
stepC n
  | even n = n `div` 2
  | otherwise = 3 * n + 1

-- ---------------------------------------------------------------------------
-- spelling 1 ⟜ hand-written tail recursion
-- ---------------------------------------------------------------------------

collatzDirect :: Int -> Int
collatzDirect = go 0
  where
    go !k 1 = k
    go !k n = go (k + 1) (stepC n)

-- ---------------------------------------------------------------------------
-- spelling 2 ⟜ unfold at the Either grammar
-- ---------------------------------------------------------------------------

-- | The channel is @(steps, n)@: the accumulator the loop carries and the value
-- it tests. @unfold@ at 'Either' answers when the step returns 'Right', so the
-- terminal condition is the only branch that does.
collatzUnfold :: Mutant -> Int -> Int
collatzUnfold m n0 = unfold g (0, n0)
  where
    g :: (Int, Int) -> Either (Int, Int) Int
    g (!k, n)
      | n <= 1 = Right k
      | otherwise = Left (if m == UnfoldSlip then k else k + 1, stepC n)

-- ---------------------------------------------------------------------------
-- spelling 3 ⟜ Knot at the cocartesian tensor
-- ---------------------------------------------------------------------------

-- | The same loop with the feedback wire named: @Knot Either (->) (Int, Int)
-- Int@ is a step of type @(Int, Int) -> Either (Int, Int) Int@, and the runner
-- ties the @Left@ back to the entry. Nothing here knows it is a loop — that is
-- the trace, and it is the whole difference in reading.
collatzKnot :: Mutant -> Int -> Int
collatzKnot m n0 = fst (run (Knot go) (0, n0))
  where
    -- the step sees the cocartesian itself: the seed enters as 'Right', the
    -- feedback returns as 'Left', and the answer leaves as 'Right' — so both
    -- sides carry the same pair and the two clauses are one function written
    -- twice, which is the asymmetry the type admits and this loop does not need.
    go :: Either (Int, Int) (Int, Int) -> Either (Int, Int) (Int, Int)
    go = \case
      Right (k, n) -> body k n
      Left (k, n) -> body k n
    body :: Int -> Int -> Either (Int, Int) (Int, Int)
    body !k n
      | n <= 1 = if m == KnotSlip then Right (k + 1, n) else Right (k, n)
      | otherwise = Left (k + 1, stepC n)

-- ---------------------------------------------------------------------------
-- witness
-- ---------------------------------------------------------------------------

rangeLo, rangeHi :: Int
rangeLo = 1
rangeHi = 100000

range :: [Int]
range = [rangeLo .. rangeHi]

witness :: Mutant -> IO Bool
witness m = do
  let direct = map collatzDirect range
      unfolded = map (collatzUnfold m) range
      knotted = map (collatzKnot m) range
      badU = [(n, a, b) | (n, a, b) <- zip3 range direct unfolded, a /= b]
      badK = [(n, a, b) | (n, a, b) <- zip3 range direct knotted, a /= b]
  printf "n\t%d..%d\n" rangeLo rangeHi
  printf "direct\ttotal steps\t%d\n" (sum direct)
  unless (null badU) $ do
    forM_ (take 3 badU) \(n, a, b) -> printf "  unfold differs at %d: direct %d, unfold %d\n" n a b
    hPutStrLn stderr ("unfold: " <> show (length badU) <> " inputs differ")
  unless (null badK) $ do
    forM_ (take 3 badK) \(n, a, b) -> printf "  knot differs at %d: direct %d, knot %d\n" n a b
    hPutStrLn stderr ("knot: " <> show (length badK) <> " inputs differ")
  let ok = null badU && null badK && not (null direct)
  printf
    "%s witness: %d inputs, unfold %d differing, knot %d differing\n"
    (if ok then "PASS" else "FAIL")
    (length range)
    (length badU)
    (length badK)
  pure ok

-- ---------------------------------------------------------------------------
-- cost
-- ---------------------------------------------------------------------------

-- | Paired, interleaved, order-alternating, sign-counted.
--
-- Three designs, and the reason for the third. Timing each arm on its own and
-- taking a minimum is a between-arm comparison on a box that drifts between
-- arms: the ordering flipped between invocations. Timing all three back to back
-- inside a sweep fixes the drift but leaves one arm at the head of every sweep,
-- and the head arm starts cold — after the previous sweep nothing has touched
-- the data. Knot-first on every sweep cost up to 1.73× where knot-last cost at
-- most 0.86×, and the medians did not move. So the order alternates by sweep
-- parity: no sweep begins at a cold start, because the sweep before it just
-- touched the same data. The design is printed with the numbers, because a
-- ratio whose arm order is unknown cannot be read.
measure :: IO ()
measure = do
  let sample = take 2000 range
      reps = 5 :: Int
      sweeps = 15 :: Int
      arm f = evaluate (sum (map (f NoMutant) sample))
      timed f = do
        t0 <- getCPUTime
        mapM_ (\_ -> arm f) [1 .. reps]
        t1 <- getCPUTime
        pure (fromIntegral (t1 - t0) / 1000 / fromIntegral reps :: Double)
      -- odd sweeps run direct-unfold-knot, even sweeps the mirror
      sweep i
        | odd i = do
            d <- timed (const collatzDirect)
            u <- timed collatzUnfold
            k <- timed collatzKnot
            pure (d, u, k)
        | otherwise = do
            k <- timed collatzKnot
            u <- timed collatzUnfold
            d <- timed (const collatzDirect)
            pure (d, u, k)
  printf "sample\t%d inputs\treps\t%d\tsweeps\t%d\n" (length sample) reps sweeps
  printf "design\tpaired, arm order alternates by sweep parity (d-u-k on odd, k-u-d on even)\n"
  rs <- mapM sweep [1 .. sweeps]
  let ds = [d | (d, _, _) <- rs]
      ur = [u / d | (d, u, _) <- rs]
      kr = [k / d | (d, _, k) <- rs]
      ku = [k / u | (_, u, k) <- rs]
      knotCheaper = length [() | x <- ku, x < 1]
      unfoldCheaper = length [() | x <- ku, x > 1]
      med xs = let ys = sort xs in ys !! (length ys `div` 2)
  printf "direct\tmedian %8.0f ns\tmin %8.0f\tmax %8.0f\n" (med ds) (minimum ds) (maximum ds)
  printf "unfold/direct\tmedian %.2fx\tmin %.2fx\tmax %.2fx\n" (med ur) (minimum ur) (maximum ur)
  printf "knot/direct  \tmedian %.2fx\tmin %.2fx\tmax %.2fx\n" (med kr) (minimum kr) (maximum kr)
  printf "knot/unfold  \tmedian %.2fx\tmin %.2fx\tmax %.2fx\n" (med ku) (minimum ku) (maximum ku)
  printf
    "sign test\tknot cheaper in %d of %d sweeps, unfold cheaper in %d\n"
    knotCheaper
    sweeps
    unfoldCheaper

main :: IO ()
main = do
  args <- getArgs
  let mutant = case filter (/= "--measure") args of
        ("--mutant" : "unfold" : _) -> UnfoldSlip
        ("--mutant" : "knot" : _) -> KnotSlip
        _ -> NoMutant
      measuring = "--measure" `elem` args
  printf "mutant\t%s\n" (show mutant)
  if measuring
    then measure >> exitSuccess
    else do
      ok <- witness mutant
      if ok then exitSuccess else exitFailure
