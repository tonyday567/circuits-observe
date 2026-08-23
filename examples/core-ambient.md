# Core test: ambientBy specialization

Historical card. The original `app/CoreTest.hs` checked whether GHC could
eliminate the `reify` call inside `ambientBy` for the common `Knot (Lift body)`
case.

> Note: `ambient`, `ambientBy`, `reify`, `Knot`, and `Lift` were removed in the
> circuits refactor. The current API uses `strength` for state threading and
> `yank` / `base` from `Circuit.Trace` for lazy knots.

## The question

`ambientBy` routes state through a circuit. For `Knot (Lift body)`, the body is
already a plain arrow, so there is no need to `reify` the `Knot` and then
`untrace` it.

```haskell
body :: Either Int Int -> Either Int Int
body (Left cur) = if cur >= 5 then Right cur else Left (cur + 1)
body (Right seed) = body (Left seed)

testCurrent :: Int
testCurrent =
  let c = ambient (Knot (Lift body))
   in case reify c (Right 1) of Right r -> r; Left _ -> error "leaked"

testPatched :: Int
testPatched =
  let c = ambientBy' braid (Knot (Lift body))
   in case reify c (Right 1) of Right r -> r; Left _ -> error "leaked"
```

## Lesson

Specializing `ambientBy` for `Knot (Lift _)` removes a layer of interpreter
indirection. The fix was later merged into the library's `ambientBy`.
