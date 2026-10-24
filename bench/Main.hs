-- Reproduce free-category oracle + compare circuits Free/Hyper
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE GADTs #-}

module Main where

import Circuit (observe, run)
import Circuit.Category qualified as Circ
import Circuit.Hyper (lift)
import Circuit.Syntax (Free (..), bind)
import Control.Category
import Control.Category.Free
import Criterion
import Criterion.Main
import Prelude hiding (id, (.))

-- Oracle's Alg GADT
data Alg a b where
  Add :: !Int -> Alg Int Int
  Mul :: !Int -> Alg Int Int

interpret :: Alg a b -> a -> b
interpret (Add i) = (+ i)
interpret (Mul i) = (* i)

-- Oracle's construction patterns
fromListR :: (Category (f Alg)) => (Int -> f Alg Int Int) -> [[Int]] -> f Alg Int Int
fromListR f = foldr (\is c -> foldr (\i c' -> f i . c') id is . c) id

fromListRL :: (Category (f Alg)) => (Int -> f Alg Int Int) -> [[Int]] -> f Alg Int Int
fromListRL f = foldr (\is c -> foldl (\c' i -> c' . f i) id is . c) id

fromListL :: (Category (f Alg)) => (Int -> f Alg Int Int) -> [[Int]] -> f Alg Int Int
fromListL f = foldl' (\c is -> c . foldl' (\c' i -> c' . f i) id is) id

fromListLR :: (Category (f Alg)) => (Int -> f Alg Int Int) -> [[Int]] -> f Alg Int Int
fromListLR f = foldr (\is c -> foldl' (\c' i -> c' . f i) id is . c) id

fromListM' :: (Category (f Alg)) => (Int -> f Alg Int Int) -> [Int] -> f Alg Int Int
fromListM' f is =
  foldl'
    (\c (i, x) -> if x then c . f i else f i . c)
    id
    (zip is (cycle [True, False]))

fromListM :: (Category (f Alg)) => (Int -> f Alg Int Int) -> [[Int]] -> f Alg Int Int
fromListM f iss =
  foldl'
    ( \c (is, x) ->
        if x
          then c . fromListM' f is
          else fromListM' f is . c
    )
    id
    (zip iss (cycle [True, False]))

-- Construction patterns for Free (->) (,): same logic, different type.
-- The substrate's 'Free' is a category in 'Circuit.Category', not
-- 'Control.Category' (the oracle's class), so composition is bound locally.
fromListRFree :: (Int -> Free (->) Int Int) -> [[Int]] -> Free (->) Int Int
fromListRFree f = foldr (\is c -> foldr (\i c' -> f i .%. c') unit is .%. c) unit
  where
    (.%.) = (Circ..)
    unit = Circ.id

fromListLFree :: (Int -> Free (->) Int Int) -> [[Int]] -> Free (->) Int Int
fromListLFree f = foldl' (\c is -> c .%. foldl' (\c' i -> c' .%. f i) unit is) unit
  where
    (.%.) = (Circ..)
    unit = Circ.id

-- Environments
setupEnv100, setupEnv250, setupEnv500 :: [[Int]]
setupEnv100 = replicate 100 [1 .. 100]
setupEnv250 = replicate 250 [1 .. 250]
setupEnv500 = replicate 500 [1 .. 500]

-- Lifters for our types
liftF :: Int -> Free (->) Int Int
liftF i = FreeLift (+ i)

main :: IO ()
main =
  defaultMain
    [ env (pure setupEnv100) $ \ints ->
        bgroup
          "main"
          [ bgroup
              "Queue 100"
              [ bench "right right" $ whnf (\c -> foldNatQ interpret c 0) (fromListR (liftQ . Add) ints),
                bench "right left" $ whnf (\c -> foldNatQ interpret c 0) (fromListRL (liftQ . Add) ints),
                bench "left left " $ whnf (\c -> foldNatQ interpret c 0) (fromListL (liftQ . Add) ints),
                bench "left right" $ whnf (\c -> foldNatQ interpret c 0) (fromListLR (liftQ . Add) ints),
                bench "alternate " $ whnf (\c -> foldNatQ interpret c 0) (fromListM (liftQ . Add) ints)
              ],
            bgroup
              "ListTr 100"
              [ bench "right right" $ whnf (\c -> foldNatL interpret c 0) (fromListR (liftL . Add) ints),
                bench "right left" $ whnf (\c -> foldNatL interpret c 0) (fromListRL (liftL . Add) ints),
                bench "left left " $ whnf (\c -> foldNatL interpret c 0) (fromListL (liftL . Add) ints),
                bench "left right" $ whnf (\c -> foldNatL interpret c 0) (fromListLR (liftL . Add) ints),
                bench "alternate " $ whnf (\c -> foldNatL interpret c 0) (fromListM (liftL . Add) ints)
              ],
            bgroup
              "C 100"
              [ bench "right right" $ whnf (\c -> foldNatC interpret c 0) (fromListR (liftC . Add) ints),
                bench "right left" $ whnf (\c -> foldNatC interpret c 0) (fromListRL (liftC . Add) ints),
                bench "left left" $ whnf (\c -> foldNatC interpret c 0) (fromListL (liftC . Add) ints),
                bench "left right" $ whnf (\c -> foldNatC interpret c 0) (fromListLR (liftC . Add) ints),
                bench "alternate" $ whnf (\c -> foldNatC interpret c 0) (fromListM (liftC . Add) ints)
              ],
            bgroup
              "Free 100"
              [ bench "right right" $ whnf (`run` 0) (fromListRFree liftF ints),
                bench "left left " $ whnf (`run` 0) (fromListLFree liftF ints)
              ],
            bgroup
              "Hyper 100"
              [ bench "right right" $ whnf (`observe` 0) . bind lift $ fromListRFree liftF ints,
                bench "left left " $ whnf (`observe` 0) . bind lift $ fromListLFree liftF ints
              ]
          ],
      env (pure setupEnv250) $ \ints ->
        bgroup
          "main"
          [ bgroup
              "Queue 250"
              [bench "right right" $ whnf (\c -> foldNatQ interpret c 0) (fromListR (liftQ . Add) ints)],
            bgroup
              "ListTr 250"
              [bench "right right" $ whnf (\c -> foldNatL interpret c 0) (fromListR (liftL . Add) ints)],
            bgroup
              "Free 250"
              [bench "right right" $ whnf (`run` 0) (fromListRFree liftF ints)],
            bgroup
              "Hyper 250"
              [bench "right right" $ whnf (`observe` 0) . bind lift $ fromListRFree liftF ints]
          ],
      env (pure setupEnv500) $ \ints ->
        bgroup
          "main"
          [ bgroup
              "Queue 500"
              [bench "right right" $ whnf (\c -> foldNatQ interpret c 0) (fromListR (liftQ . Add) ints)],
            bgroup
              "ListTr 500"
              [bench "right right" $ whnf (\c -> foldNatL interpret c 0) (fromListR (liftL . Add) ints)],
            bgroup
              "Free 500"
              [bench "right right" $ whnf (`run` 0) (fromListRFree liftF ints)],
            bgroup
              "Hyper 500"
              [bench "right right" $ whnf (`observe` 0) . bind lift $ fromListRFree liftF ints]
          ]
    ]
