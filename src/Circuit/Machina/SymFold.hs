-- | Parallel fold ≡ sequential fold, serviced by 'Circuit.SMC'.
--
-- SubHask packages this as 'Partitionable' + @parallel@ (split container,
-- monoid-hom each piece, monoid-combine). In the substrate the same law is a
-- property of symmetric monoidal structure:
--
-- @
--   run (Lift combine . Par (Lift f) (Lift f)) (as, bs)
--     == f (as <> bs)
-- @
--
-- whenever @f@ is a monoid homomorphism. Binary 'Par' extends to n-way by
-- partitioning and a monoid tree; that is the SMC reading of parallel fold.
module Circuit.Machina.SymFold
  ( symFoldOracles,

    -- * exposed for inspection
    parSum2,
    parFoldTree,
    partitionBlocked,
    sequentialSum,
  )
where

import Circuit.Category (Category (..))
import Circuit.SMC (SMC)
import Circuit.SMC qualified as SMC
import Circuit.Syntax (eval)
import Circuit.Tensor (Tensor (..))
import Data.Monoid (Sum (..))
import Prelude hiding (id, (.))
import Prelude qualified as P

-- | Sequential monoid homomorphism: list → sum.
sequentialSum :: [Int] -> Int
sequentialSum = foldl' (P.+) 0

-- | SMC diagram: fold two lists in parallel, then monoid-combine.
--
-- @
--   ([Int],[Int])  ─Par sum sum─►  (Int,Int)  ─(+)─►  Int
-- @
parSum2 :: SMC (,) (->) ([Int], [Int]) Int
parSum2 = SMC.lift (P.uncurry (P.+)) . tensor (SMC.lift sequentialSum) (SMC.lift sequentialSum)

-- | Evaluate the two-wire parallel fold.
runParSum2 :: ([Int], [Int]) -> Int
runParSum2 = eval parSum2

-- | Binary tree fold: recurse on halves, monoid-combine.
--
-- Same law as n-way partition fold; the split is binary rather than
-- blocked. Runtime sparks are out of scope — this is the equality oracle.
parFoldTree :: [Int] -> Int
parFoldTree [] = 0
parFoldTree [x] = x
parFoldTree xs =
  let (as, bs) = P.splitAt (P.length xs `P.div` 2) xs
   in parFoldTree as P.+ parFoldTree bs

-- | Blocked partition into at most @n@ non-empty chunks (SubHask-style).
partitionBlocked :: Int -> [a] -> [[a]]
partitionBlocked n xs
  | n P.<= 0 = [xs]
  | P.null xs = []
  | otherwise =
      let size' = P.length xs
          len = size' `P.div` n P.+ if size' `P.rem` n P.== 0 then 0 else 1
          go [] = []
          go ys =
            let (a, b) = P.splitAt len ys
             in a : go b
       in P.filter (P.not . P.null) (go xs)

-- | n-way: partition, sequential fold each block, monoid-combine.
--
-- This is @parallelBlockedN@ without sparks — the /law/, not the runtime.
parFoldN :: Int -> [Int] -> Int
parFoldN n xs =
  sequentialSum (P.map sequentialSum (partitionBlocked n xs))

-- | SMC interchange on a monoid hom: two maps in parallel then combine.
--
-- @f@ here is @Sum@: map each list element, mconcat. Parallel on two lists:
--
-- @
--   run (Lift (uncurry <> ) . Par (Lift foldMap) (Lift foldMap))
-- @
parFoldMap2 :: ([Int], [Int]) -> Int
parFoldMap2 =
  eval
    ( SMC.lift (\(Sum a, Sum b) -> a P.+ b)
        . tensor
          (SMC.lift (foldMap Sum))
          (SMC.lift (foldMap Sum)) ::
        SMC (,) (->) ([Int], [Int]) Int
    )

pass :: String -> Bool -> IO ()
pass name ok =
  if ok
    then putStrLn $ "  PASS " ++ name
    else error $ "  FAIL " ++ name

-- | Run parallel≡sequential oracles.
symFoldOracles :: IO ()
symFoldOracles = do
  putStrLn "circuits-observe/sym: parallel fold ≡ sequential fold"
  let xs = [1 .. 20] :: [Int]
      (as, bs) = P.splitAt 7 xs

  pass "parSum2 (split) == sequentialSum" $
    runParSum2 (as, bs) P.== sequentialSum xs

  pass "parSum2 empty/rest" $
    runParSum2 ([], xs) P.== sequentialSum xs
      P.&& runParSum2 (xs, []) P.== sequentialSum xs

  pass "parFoldTree == sequentialSum" $
    parFoldTree xs P.== sequentialSum xs
      P.&& parFoldTree [] P.== 0
      P.&& parFoldTree [42] P.== 42

  pass "parFoldN k == sequentialSum (k=1..8)" $
    P.all (\k -> parFoldN k xs P.== sequentialSum xs) [1 .. 8]

  pass "partitionBlocked reassembly (++ )" $
    P.all
      ( \k ->
          P.concat (partitionBlocked k xs) P.== xs
      )
      [1 .. 8]

  pass "partitionBlocked length ≤ n" $
    P.all
      ( \k ->
          P.length (partitionBlocked k xs) P.<= k
      )
      [1 .. 8]

  pass "parFoldMap2 (Sum hom) == sequentialSum" $
    parFoldMap2 (as, bs) P.== sequentialSum xs

  -- monoid hom property on a single wire (baseline)
  pass "sequentialSum is monoid hom (concat)" $
    sequentialSum (as P.++ bs) P.== sequentialSum as P.+ sequentialSum bs
