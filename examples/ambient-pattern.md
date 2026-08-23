# The ambient pattern

Historical card. The original `app/AmbientBench.hs`, `VerifyAmbient.hs`, and
`FmapBreaks.hs` explored why `ambient` needs the braid and why `fmap` alone
breaks the loop.

> Note: `ambient`, `Knot`, `Lift`, and `reify` were removed in the circuits
> refactor. The current API threads a state wire with `strength` and builds
> lazy knots with `yank` / `base` from `Circuit.Trace`.

## Correctness: ambient vs fmap

`ambient = br . fmap body . br` threads a state wire through a `Knot`. Using
`fmap body` alone wraps the feedback signal in `Right`, causing the loop to exit
after one step.

```haskell
body :: Either Int Int -> Either Int Int
body (Left cur) = if cur >= 3 then Right cur else Left (cur + 1)
body (Right seed) = body (Left seed)

-- Works: braid routes the state wire correctly.
manualAmbient :: Int
manualAmbient =
  let br (Left s) = Right (Left s)
      br (Right (Left a)) = Left a
      br (Right (Right b)) = Right (Right b)
      f = br . fmap body . br
   in case reify (Knot (Lift f)) (Right 1) of Right r -> r; Left _ -> error "leaked"

-- Broken: fmap body alone exits after one step.
fmapVersion :: Either Int Int
fmapVersion = reify (Knot (Lift (fmap body))) (Right 1)
```

## Performance: old vs new ambientBy

The old `ambientBy` called `reify` on every `Knot`. The new version pattern
matches `Knot (Lift body)` and skips the reify for that common case.

```haskell
ambientByOld br (Knot k) = Knot (Lift (dimap br br (untrace (reify k))))
ambientByNew br (Knot (Lift f)) = Knot (Lift (dimap br br (untrace f)))
ambientByNew br k = ambientBy br k
```

On a 100 000-step loop this avoided the interpreter overhead of the reify call.

## Lesson

The braid is not optional — it is what keeps the state wire separate from the
loop signal. And a tiny rewrite in `ambientBy` removes a whole interpreter pass
for the common `Knot (Lift _)` shape.
