# Euler solutions as circuits

Historical card. The original `app/Bench.hs` compared plain Euler solutions
against circuit-ported versions using `ticksN` from `circuits-meter`.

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

## Old code shape

```haskell
import Circuit.Meter.Time (ticksN)
import Control.DeepSeq (NFData, force)

bench :: (NFData b, Show b) => String -> (a -> b) -> a -> IO ()
bench name f x = do
  (ns, r) <- ticksN 10 (force . f) x
  let us = fromIntegral ns / 1000 :: Double
  putStrLn $ name <> ": " <> show r <> " (" <> show us <> " µs)"
```

## Lesson

`ambient` (now removed) was free only when it actually moved mutable state.
For read-only state, threading the value through the feedback channel was
faster than the braid pass-through. The current API uses `strength` for state
threading.
