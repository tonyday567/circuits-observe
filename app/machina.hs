-- | Machine observation for the circuits substrate.
--
-- This is the machinarium treatment for @circuits@: inward study of how
-- the code behaves on the machine. It is not a benchmark against other
-- libraries; it measures the substrate itself so gaps can be named,
-- classified, and followed over time.
module Main where

import Circuit.Category (Category (..))
import Circuit.Meter (Bracket (..), Nanos (..), clock, nShot, time)
import Circuit.Syntax (Free (..), run)
import Control.DeepSeq (NFData (..))
import Control.Monad (replicateM_, void)
import Prelude hiding (id, (.))

-- | A small integer chain for forcing the result.
newtype I = I {unI :: Int}
  deriving (Eq, Show)

instance NFData I where
  rnf (I n) = rnf n

-- | Direct function composition: the baseline.
baseline :: Int -> (Int -> Int)
baseline = go
  where
    go 0 = id
    go k = (+ 1) . go (k - 1)
{-# NOINLINE baseline #-}

-- | Build a free-category expression of the same shape.
freeChain :: Int -> Free (->) I I
freeChain = go
  where
    go 0 = FreeLift id
    go k = FreeLift (I . (+ 1) . unI) . go (k - 1)
{-# NOINLINE freeChain #-}

-- | A single run/interpretation step, timed.
observeFreeze :: IO ()
observeFreeze = do
  putStrLn "-- run (interpret Free -> base arrow)"
  result <- nShot 1 (time (run . freeChain)) 1000
  case result of
    Nothing -> error "circuits-machina: empty freeze measurement"
    Just (samples, f) -> putStrLn $ "  run n=1000: " ++ show (unNanos (sum samples)) ++ " ns, result " ++ show (f (I 0))

average :: [Nanos] -> Nanos
average samples = sum samples `div` fromIntegral (length samples)

warmupClock :: IO ()
warmupClock = replicateM_ 100 (void (before clock))

-- | Compare interpretation cost against direct composition.
observeInterpretVsBaseline :: IO ()
observeInterpretVsBaseline = do
  putStrLn "-- interpreted vs baseline"
  warmupClock
  interpreted <- nShot 100 (time (run . freeChain)) 1000
  warmupClock
  baselineResult <- nShot 100 (time baseline) 1000
  case (interpreted, baselineResult) of
    (Just (ti, fi), Just (tb, fb)) -> do
      putStrLn $ "  interpreted n=1000: " ++ show (unNanos (average ti)) ++ " ns/iter, result " ++ show (fi (I 0))
      putStrLn $ "  baseline    n=1000: " ++ show (unNanos (average tb)) ++ " ns/iter, result " ++ show (fb 0)
    _ -> error "circuits-machina: empty measurement"

-- | Measure the cost of constructing a free expression.
observeBuild :: IO ()
observeBuild = do
  putStrLn "-- free expression construction"
  result <- nShot 1 (time (depth . freeChain)) 10000
  case result of
    Nothing -> error "circuits-machina: empty build measurement"
    Just (samples, d) -> putStrLn $ "  build n=10000: " ++ show (unNanos (sum samples)) ++ " ns, expr depth " ++ show d
  where
    depth :: Free (->) a b -> Int
    depth (FreeLift _) = 1
    depth (FreeCompose g f) = 1 + max (depth g) (depth f)
    {-# NOINLINE depth #-}

main :: IO ()
main = do
  putStrLn "circuits-observe"
  observeFreeze
  observeInterpretVsBaseline
  observeBuild
