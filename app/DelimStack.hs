-- | Sanity-check the stack behaviour of the two Trace Either instances.
--
-- The K IO implementation uses delimited-continuation primops for constant-stack
-- iteration, while the pure (->) instance builds stack. Run with a small stack to
-- confirm both survive:
--
--   cabal run delim-stack -- +RTS -K8k -RTS
module Main where

import Circuit.Category (K (..), runK, (.))
import Circuit.Traced (trace)
import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Same workloads as DelimBench / DelimChart
-- ---------------------------------------------------------------------------

stepPure :: Int -> Int -> Either Int Int
stepPure limit n
  | n < limit = Left (n + 1)
  | otherwise = Right n

countPure :: Int -> Int -> Int
countPure limit = trace (either (stepPure limit) (stepPure limit))

stepIO :: Int -> Int -> IO (Either Int Int)
stepIO limit n
  | n < limit = pure (Left (n + 1))
  | otherwise = pure (Right n)

countIO :: Int -> Int -> IO Int
countIO limit = runK (trace (K body))
  where
    body (Left n) = stepIO limit n
    body (Right n) = stepIO limit n

-- ---------------------------------------------------------------------------
-- Run each under the same stack budget and report survival / overflow
-- ---------------------------------------------------------------------------

trial :: String -> Int -> IO Int -> IO ()
trial name n action = do
  result <- try (action >>= evaluate . force)
  case result of
    Left (_ :: SomeException) -> putStrLn $ name <> " n=" <> show n <> ": stack overflow"
    Right r -> putStrLn $ name <> " n=" <> show n <> ": result=" <> show r

main :: IO ()
main = do
  let n = 500000
  putStrLn $ "delim-stack: counting to " <> show n <> " under the process stack limit\n"
  trial "Trace Either (->)        " n (pure (countPure n 0))
  trial "Trace Either (K IO)        " n (countIO n 0)
