# Free vs Hyper

Historical card. The original `app/FreeVsHyper.hs` and `bench/Main.hs`
compared the initial `Free` and `Trace` encodings against the final `Hyper`
encoding using `circuits-meter` and Criterion.

## Representations

- `Free (->)` — free category, two constructors (`FreeLift`, `FreeCompose`).
- `Trace (,) (->)` — free traced category, adds `Knot`.
- `Hyper` — final coinductive encoding; feedback is structural in the type.

## Conversion paths

```haskell
bind Circuit.Hyper.lift :: Free (->) a b -> Hyper a b
encode                   :: Trace (,) (->) a b -> Hyper a b
observe                  :: Hyper a b -> (a -> b)
runHyper                 :: Hyper a a -> a
```

Note: `flatten :: Hyper a b -> Trace (,) (->) a b` was removed in the refactor.

## Old benchmark shape

```haskell
bench name runs f x = do
  (ns, r) <- ticksN runs f x
  let us = fromIntegral ns / 1000 :: Double
  putStrLn $ name <> ": " <> showFFloat (Just 2) us "" <> " µs avg"
```

Compared right- and left-folded compositions at sizes 100, 250, and 500.

## Lesson

`Hyper` avoids the GADT overhead of `Trace`/`Free` once the circuit is built,
but building it from a `Free` value pays an encoding cost. The right benchmark
measures both construction and execution.
