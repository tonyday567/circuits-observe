-- | Benchmark the overhead of threading an ambient state wire through a Knot.
--
-- 'ambient' slides a state component past a circuit. For 'Knot (Lift body)',
-- the specialized 'ambientBy' path avoids a 'reify' interpreter pass. This
-- card measures whether that specialization is visible in time and allocation.
module Main where

import Circuit
import Circuit.Meter.Time (Nanos, ticksN)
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
direct = run (Knot body)

-- | Ambient-threaded knot with a String label riding alongside.
ambiented :: (String, ()) -> (String, [Int])
ambiented = run (ambient (Knot body))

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
