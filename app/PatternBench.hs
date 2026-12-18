-- | Irrefutable vs strict tuple patterns in the @(,)@ trace.
--
-- The 'Trace (,) (->)' instance uses a lazy pattern:
--
-- > trace f b = let ~(a, c) = f (a, b) in c
--
-- Without the tilde the recursive channel is forced before it is produced,
-- causing a black hole for cyclic definitions. This card benchmarks the
-- difference on a definition that *can* survive strict matching.
module Main where

import Circuit.Meter (Nanos, nShot, timeIO)
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Numeric (showFFloat)

-- ---------------------------------------------------------------------------
-- Two knot-tying strategies
-- ---------------------------------------------------------------------------

-- | Lazy irrefutable pattern: the standard 'Trace (,) (->)' behaviour.
lazyKnot :: (([Int], ()) -> ([Int], [Int])) -> () -> [Int]
lazyKnot f () = let ~(s, c) = f (s, ()) in c

-- | Strict tuple pattern: forces the channel before it is produced.
strictKnot :: (([Int], ()) -> ([Int], [Int])) -> () -> [Int]
strictKnot f () = let (s, c) = f (s, ()) in c

-- | A finite cyclic stream: each output depends on a *suffix* of the stream,
-- not on its own prefix, so strict matching does not immediately diverge.
body :: ([Int], ()) -> ([Int], [Int])
body (s, ()) =
  let next = 1 : s
   in (next, take 100 next)

-- ---------------------------------------------------------------------------
-- Reporting
-- ---------------------------------------------------------------------------

fmtMs :: Nanos -> String
fmtMs n = showFFloat (Just 3) (fromIntegral n / 1_000_000 :: Double) "ms"

bench :: (NFData b) => String -> (() -> b) -> IO ()
bench name f = do
  result <- nShot 1 (timeIO (evaluate . force . f)) ()
  case result of
    Nothing -> error "pattern-bench: empty measurement"
    Just (samples, _) -> putStrLn $ name <> ": " <> fmtMs (sum samples)

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "pattern benchmark: irrefutable vs strict tuple matching\n"
  bench "lazy (~)   " (lazyKnot body)
  bench "strict     " (strictKnot body)
  putStrLn "\nNote: remove the take-100 guard and strictKnot black-holes."
