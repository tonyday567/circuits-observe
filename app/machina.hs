-- | Machine observation for the circuits substrate.
--
-- This is the machinarium treatment for @circuits@: inward study of how
-- the code behaves on the machine. It is not a benchmark against other
-- libraries; it measures the substrate itself so gaps can be named,
-- classified, and followed over time.
module Main where

import Circuit.Category (Category (..))
import Circuit.Layer (Free (..), freeze)
import Circuit.Meter.Time (tick, ticksN)
import Control.DeepSeq (NFData (..))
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

-- | A single freeze/interpretation step, timed.
observeFreeze :: IO ()
observeFreeze = do
  putStrLn "-- freeze (interpret Free -> base arrow)"
  (t, f) <- tick (freeze . freeChain) 1000
  putStrLn $ "  freeze n=1000: " ++ show t ++ " ns, result " ++ show (f (I 0))

-- | Compare interpretation cost against direct composition.
observeInterpretVsBaseline :: IO ()
observeInterpretVsBaseline = do
  putStrLn "-- interpreted vs baseline"
  (ti, fi) <- ticksN 100 (freeze . freeChain) 1000
  (tb, fb) <- ticksN 100 baseline 1000
  putStrLn $ "  interpreted n=1000: " ++ show ti ++ " ns/iter, result " ++ show (fi (I 0))
  putStrLn $ "  baseline    n=1000: " ++ show tb ++ " ns/iter, result " ++ show (fb 0)

-- | Measure the cost of constructing a free expression.
observeBuild :: IO ()
observeBuild = do
  putStrLn "-- free expression construction"
  (t, d) <- tick (depth . freeChain) 10000
  putStrLn $ "  build n=10000: " ++ show t ++ " ns, expr depth " ++ show d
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
