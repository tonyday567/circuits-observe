-- | Shared helpers for the perf-circuits benchmark suite.
--
-- These are prototypes: once they settle, the useful ones should move into
-- @circuits-meter@ (probably @Circuit.Meter.Report@ or similar).
module PerfCircuits.Helpers
  ( -- * Formatting
    fmtMs,
    fmtBytes,
    fmtRate,
    summarize,
    summarizeAvg,

    -- * Extraction
    totalTime,
    totalAlloc,

    -- * Single-shot benchmarking with time + allocation
    benchBoth,
    benchBothIO,

    -- * Averaged benchmarking with time + allocation
    benchBothN,
    benchBothNIO,

    -- * Reporting
    report,
    reportAvg,
  )
where

import Circuit
import Circuit.Meter (Meter, both)
import Circuit.Meter.Space (Bytes, allocX)
import Circuit.Meter.Stopwatch
import Circuit.Meter.Time (Nanos, timeX)
import Control.Arrow (Kleisli (..))
import Control.Category ((.), (>>>))
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Data.Map.Strict qualified as Map
import Numeric (showFFloat)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Formatting
-- ---------------------------------------------------------------------------

-- | Format nanoseconds as milliseconds.
fmtMs :: Nanos -> String
fmtMs n = showFFloat (Just 3) (fromIntegral n / 1_000_000 :: Double) "ms"

-- | Format bytes as kilobytes.
fmtBytes :: Bytes -> String
fmtBytes b = showFFloat (Just 2) (fromIntegral b / (1024 :: Double) :: Double) "KB"

-- | Format a time/space pair as "time / space".
fmtRate :: Nanos -> Bytes -> String
fmtRate t b = fmtMs t <> " / " <> fmtBytes b

-- ---------------------------------------------------------------------------
-- Extraction from a (time, allocation) stopwatch log
-- ---------------------------------------------------------------------------

-- | Total time across all laps.
totalTime :: Watches (Nanos, Bytes) (Nanos, Bytes) -> Nanos
totalTime ws = sum [t | (t, _) <- concat $ Map.elems (allLaps ws)]

-- | Total allocation across all laps.
totalAlloc :: Watches (Nanos, Bytes) (Nanos, Bytes) -> Bytes
totalAlloc ws = sum [b | (_, b) <- concat $ Map.elems (allLaps ws)]

-- | Single-line summary of total time and allocation.
summarize :: Watches (Nanos, Bytes) (Nanos, Bytes) -> String
summarize ws = fmtRate (totalTime ws) (totalAlloc ws)

-- | Single-line summary divided by @n@ for averaged benchmarks.
summarizeAvg :: Int -> Watches (Nanos, Bytes) (Nanos, Bytes) -> String
summarizeAvg n ws = fmtRate (totalTime ws `div` fromIntegral n) (totalAlloc ws `div` fromIntegral n)

-- ---------------------------------------------------------------------------
-- Benchmark runners
-- ---------------------------------------------------------------------------

meterBoth :: Meter (Kleisli IO) (Nanos, Bytes) (Nanos, Bytes)
meterBoth = both timeX allocX

-- | Benchmark a pure function once, forcing result to NF.
benchBoth :: (NFData b) => (a -> b) -> a -> IO (b, Watches (Nanos, Bytes) (Nanos, Bytes))
benchBoth f x = runKleisli (run pipeline) (f, x)
  where
    pipeline =
      start meterBoth "total"
        >>> carry (Kleisli (\(g, y) -> evaluate (force (g y))))
        >>> stop meterBoth "total"

-- | Benchmark an IO action once, forcing result to NF.
benchBothIO :: (NFData b) => (a -> IO b) -> a -> IO (b, Watches (Nanos, Bytes) (Nanos, Bytes))
benchBothIO f x = runKleisli (run pipeline) (f, x)
  where
    pipeline =
      start meterBoth "total"
        >>> carry (Kleisli (\(g, y) -> g y >>= evaluate . force))
        >>> stop meterBoth "total"

-- | Benchmark a pure function @n@ times, recording total time + allocation.
benchBothN :: (NFData b) => Int -> (a -> b) -> a -> IO (b, Watches (Nanos, Bytes) (Nanos, Bytes))
benchBothN n f x = runKleisli (run pipeline) (f, x)
  where
    pipeline = meterItN n meterBoth "total" (Kleisli (\(g, y) -> evaluate (force (g y))))

-- | Benchmark an IO action @n@ times, recording total time + allocation.
benchBothNIO :: (NFData b) => Int -> (a -> IO b) -> a -> IO (b, Watches (Nanos, Bytes) (Nanos, Bytes))
benchBothNIO n f x = runKleisli (run pipeline) (f, x)
  where
    pipeline = meterItN n meterBoth "total" (Kleisli (\(g, y) -> g y >>= evaluate . force))

-- ---------------------------------------------------------------------------
-- Reporting
-- ---------------------------------------------------------------------------

-- | Print a named total summary.
report :: String -> Watches (Nanos, Bytes) (Nanos, Bytes) -> IO ()
report name ws = putStrLn $ "  " <> name <> ": " <> summarize ws

-- | Print a named per-iteration summary for an averaged benchmark.
reportAvg :: Int -> String -> Watches (Nanos, Bytes) (Nanos, Bytes) -> IO ()
reportAvg n name ws = putStrLn $ "  " <> name <> ": " <> summarizeAvg n ws
