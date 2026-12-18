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

import Circuit.Meter (Bytes, Nanos, nShot, timeSpaceIO)
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Control.Monad ((>=>))
import Numeric (showFFloat)

-- | Time and raw-allocation samples for one benchmark.
type Samples = [(Nanos, Bytes)]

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
-- Extraction from time and allocation samples
-- ---------------------------------------------------------------------------

-- | Total time across all samples.
totalTime :: Samples -> Nanos
totalTime = sum . map fst

-- | Total raw allocation across all samples.
totalAlloc :: Samples -> Bytes
totalAlloc = sum . map snd

-- | Single-line summary of total time and allocation.
summarize :: Samples -> String
summarize samples = fmtRate (totalTime samples) (totalAlloc samples)

-- | Single-line summary divided by @n@ for averaged benchmarks.
summarizeAvg :: Int -> Samples -> String
summarizeAvg n samples = fmtRate (totalTime samples `div` fromIntegral n) (totalAlloc samples `div` fromIntegral n)

-- ---------------------------------------------------------------------------
-- Benchmark runners
-- ---------------------------------------------------------------------------

-- | Benchmark a pure function once, forcing result to NF.
benchBoth :: (NFData b) => (a -> b) -> a -> IO (b, Samples)
benchBoth f x = do
  result <- nShot 1 (timeSpaceIO (evaluate . force . f)) x
  case result of
    Nothing -> error "benchBoth: empty measurement"
    Just (samples, b) -> pure (b, samples)

-- | Benchmark an IO action once, forcing result to NF.
benchBothIO :: (NFData b) => (a -> IO b) -> a -> IO (b, Samples)
benchBothIO f x = do
  result <- nShot 1 (timeSpaceIO (f >=> evaluate . force)) x
  case result of
    Nothing -> error "benchBothIO: empty measurement"
    Just (samples, b) -> pure (b, samples)

-- | Benchmark a pure function @n@ times, retaining continuous time and raw-allocation samples.
benchBothN :: (NFData b) => Int -> (a -> b) -> a -> IO (b, Samples)
benchBothN n f x = do
  result <- nShot (max 1 n) (timeSpaceIO (evaluate . force . f)) x
  case result of
    Nothing -> error "benchBothN: empty measurement"
    Just (samples, b) -> pure (b, samples)

-- | Benchmark an IO action @n@ times, retaining continuous time and raw-allocation samples.
benchBothNIO :: (NFData b) => Int -> (a -> IO b) -> a -> IO (b, Samples)
benchBothNIO n f x = do
  result <- nShot (max 1 n) (timeSpaceIO (f >=> evaluate . force)) x
  case result of
    Nothing -> error "benchBothNIO: empty measurement"
    Just (samples, b) -> pure (b, samples)

-- ---------------------------------------------------------------------------
-- Reporting
-- ---------------------------------------------------------------------------

-- | Print a named total summary.
report :: String -> Samples -> IO ()
report name samples = putStrLn $ "  " <> name <> ": " <> summarize samples

-- | Print a named per-iteration summary for an averaged benchmark.
reportAvg :: Int -> String -> Samples -> IO ()
reportAvg n name samples = putStrLn $ "  " <> name <> ": " <> summarizeAvg n samples
