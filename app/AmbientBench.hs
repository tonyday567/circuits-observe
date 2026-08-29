-- | Benchmark the overhead of threading an ambient state wire through a trace.
--
-- 'strength' slides a state component past a circuit. This card measures
-- whether that specialization is visible in time and allocation.
module Main where

import Circuit hiding (base, eval)
import Circuit.Meter.Time (Nanos, ticksN)
import Circuit.Syntax (eval)
import Circuit.Trace (base)
import Control.Category ((.))
import Control.DeepSeq (NFData, force)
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
knot :: Trace (,) (->) () [Int]
knot = yank (base body)

-- ---------------------------------------------------------------------------
-- Reporting
-- ---------------------------------------------------------------------------

fmtMs :: Nanos -> String
fmtMs n = showFFloat (Just 3) (fromIntegral n / 1_000_000 :: Double) "ms"

bench :: (NFData b) => String -> (a -> b) -> a -> IO ()
bench name f x = do
  (ns, _) <- ticksN 10 (force . f) x
  putStrLn $ name <> ": " <> fmtMs ns

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "ambient benchmark: threading a label through a lazy-knot Fibonacci stream\n"
  bench "direct Knot               " direct ()
  bench "ambient Knot (Lift body)  " ambiented ("label", ())
