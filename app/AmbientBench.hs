-- | Benchmark the overhead of threading an ambient state wire through a trace.
--
-- 'strength' slides a state component past a circuit. This card measures
-- whether that specialization is visible in time and allocation.
module Main where

import Circuit.Category ((.))
import Circuit.Meter (Bracket (..), Nanos, clock, nShot, timeIO)
import Circuit.Syntax (Syntax (Lift), eval)
import Circuit.Trace (FreeTrace)
import Circuit.Traced (Strength (..), trace)
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Control.Monad (replicateM_, void)
import Numeric (showFFloat)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Lazy-knot body
-- ---------------------------------------------------------------------------

-- | Produce the first n Fibonacci numbers via a lazy knot.
body :: ([Int], ()) -> ([Int], [Int])
body (prev, ()) =
  let fibs = 1 : 2 : zipWith (+) prev (drop 1 prev)
   in (fibs, take 1000 fibs)

-- | Direct knot.
direct :: () -> [Int]
direct = eval knot

-- | Ambient-threaded knot with a String label riding alongside.
ambiented :: (String, ()) -> (String, [Int])
ambiented = strength (eval knot)

-- | Shared lazy-knot definition, pinned to the cartesian @(,)@ tensor.
knot :: FreeTrace (,) (->) () [Int]
knot = trace (Lift body)

-- ---------------------------------------------------------------------------
-- Reporting
-- ---------------------------------------------------------------------------

fmtMs :: Nanos -> String
fmtMs n = showFFloat (Just 3) (fromIntegral n / 1_000_000 :: Double) "ms"

bench :: (NFData b) => String -> (a -> b) -> a -> IO ()
bench name f x = do
  replicateM_ 100 (void (before clock))
  result <- nShot 10 (timeIO (evaluate . force . f)) x
  case result of
    Nothing -> error "ambient-bench: empty measurement"
    Just (samples, _) -> putStrLn $ name <> ": " <> fmtMs (sum samples `div` fromIntegral (length samples))

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "ambient benchmark: threading a label through a lazy-knot Fibonacci stream\n"
  bench "direct Knot               " direct ()
  bench "ambient Knot (Lift body)  " ambiented ("label", ())
