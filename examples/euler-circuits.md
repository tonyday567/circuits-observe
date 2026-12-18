# Euler solutions as circuits

Historical card. The original `app/Bench.hs` compared plain Euler solutions
against circuit-ported versions using repeated timing from `circuits-meter`.

## Algorithms

- **Euler 2** — sum of even Fibonacci numbers ≤ limit.
  - `euler2` — plain list comprehension.
  - `euler2Wire` — lazy-knot `Wire` producing the Fibonacci stream.
- **Euler 14** — longest Collatz chain under n.
  - `euler14Array` — mutable/array baseline.
  - `euler14Step` — `Step` iteration over `Either`.
  - `euler14Direct` — array threaded through feedback channel.
  - `euler14Ambient` — read-only array threaded via `ambient`.
  - `euler14AmbientIO` — mutable memo table via `ambient` + `IORef`.

## Current code shape

```haskell
import Circuit.Meter (nShot, timeIO)
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)

bench :: (NFData b, Show b) => String -> (a -> b) -> a -> IO ()
bench name f x = do
  result <- nShot 10 (timeIO (evaluate . force . f)) x
  case result of
    Nothing -> error "empty measurement"
    Just (samples, r) -> do
      let ns = sum samples `div` fromIntegral (length samples)
          us = fromIntegral ns / 1000 :: Double
      putStrLn $ name <> ": " <> show r <> " (" <> show us <> " µs)"
```

## Lesson

`ambient` (now removed) was free only when it actually moved mutable state.
For read-only state, threading the value through the feedback channel was
faster than the braid pass-through. The current API uses `strength` for state
threading.
