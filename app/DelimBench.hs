-- | Benchmark delimited continuations: Yank Either (K IO) vs Yank Either (->).
--
-- The IO instance of 'Yank Either' uses GHC's delimited-continuation primops
-- (prompt#/control0#) to implement constant-stack iteration. This card compares
-- that against the pure (->) instance.
module Main where

import Circuit
import Circuit.Category (K (..), runK)
import PerfCircuits.Helpers (benchBoth, benchBothIO, report)
import Prelude

-- ---------------------------------------------------------------------------
-- Counting loop
-- ---------------------------------------------------------------------------

-- | Pure Either-loop body: count up from 0 to n.
stepPure :: Int -> Either Int Int
stepPure n
  | n < limit = Left (n + 1)
  | otherwise = Right n
  where
    limit = 100000

-- | K IO Either-loop body: same logic, wrapped in IO.
stepIO :: Int -> IO (Either Int Int)
stepIO n
  | n < limit = pure (Left (n + 1))
  | otherwise = pure (Right n)
  where
    limit = 100000

-- | Pure yank loop.
countPure :: Int -> Int
countPure = yank (either stepPure stepPure)

-- | IO yank loop using delimited continuations.
countIO :: Int -> IO Int
countIO = runK (yank (K body))
  where
    body (Left n) = stepIO n
    body (Right n) = stepIO n

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "delim benchmark: Either trace iteration (100k steps)"
  (_, wsPure) <- benchBoth countPure (0 :: Int)
  report "Yank Either (->)        " wsPure
  (_, wsIO) <- benchBothIO countIO (0 :: Int)
  report "Yank Either (K IO)      " wsIO
