{-# LANGUAGE BlockArguments #-}

-- | example-rle ⟜ run-length encoding a real file through the tick.
--
-- Card ⟜ ~/coffee/loom/circuit-examples.md §example 2 (restart wave, 6 Nov 2026).
--
-- RLE is the smallest machine whose answer lands at end-of-input: one run is
-- open at a time, an emit happens when the run closes, and the final run is
-- flushed only by a closing tick. The machine below is the card's shape —
-- a 'Body' whose target grammar is @Maybe :. (,)@, so a tick either emits
-- nothing (the run is still open) or emits one completed run and clears the
-- pending slot. The driver calls the machine's own 'commit' and 'emit' legs;
-- the mutants are other legs, not a second implementation beside it.
--
-- The channel carries two things rather than one: the run that just closed and
-- has not been emitted yet, and the run that is open. The card's prose says
-- "channel = the open run"; a single slot cannot hold the closed run while the
-- next one is already open, and the commit that closes a run is the same commit
-- that starts the next. The pair is the smallest channel that keeps the emit
-- rule honest, and the divergence is recorded in the card's friction section.
--
-- Default run ⟜ witness: @decode (encode f) == f@ on a pinned file, with the
-- run transcript compared against an independent grouping, and the encoded size
-- reported as a fact. @--mutant@ plants a defect that must make the witness
-- fail; the closing tick is the discriminating case, so the final run is named
-- in every report.
module Main (main) where

import Circuit.Machine (Body (..))
import Circuit.Traced ((:.) (..))
import Control.Monad (when)
import Data.Char (chr, ord)
import Data.List (group)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- the channel and the machine
-- ---------------------------------------------------------------------------

-- | A run: the token and how many times it repeats.
type Run = (Int, Int)

-- | The channel: the completed run awaiting its emit, and the open run.
type Ch = (Maybe Run, Run)

data Mutant = NoMutant | NoClose | LeExtend | DoubleClose
  deriving (Eq, Show)

-- | The card's shape, at @(->)@: @Body (,) (Maybe :. (,)) ch ch (->) Int (Int, Int)@.
-- The commit leg closes a run and opens the next; the emit leg hands back one
-- completed run and clears the pending slot.
rleWith :: Mutant -> Body (,) (Maybe :. (,)) Ch Ch (->) Int (Int, Int)
rleWith m =
  Body
    (\t -> (Nothing, (t, 1)))
    (uncurry (advanceWith m))
    (\(p, open) -> Nest (emitCh (p, open)))

-- | Extend the open run, or close it and start the next. The boundary is
-- equality: a run ends when the token changes, and @<=@ would extend across a
-- descending pair, which is the mutant this leg makes cheap to plant.
advanceWith :: Mutant -> Ch -> Int -> Ch
advanceWith m (pending, (tok, n)) i
  | m == LeExtend = if i <= tok then (pending, (tok, n + 1)) else (Just (tok, n), (i, 1))
  | i == tok = (pending, (tok, n + 1))
  | otherwise = (Just (tok, n), (i, 1))

-- | The emit rule: @Nothing@ while a run is open, one completed run when the
-- channel holds one, and the pending slot cleared behind it.
emitCh :: Ch -> Maybe (Ch, Run)
emitCh (Just r, open) = Just ((Nothing, open), r)
emitCh (Nothing, _) = Nothing

-- | The closing tick. There is no end-of-input in the step type — the tick is
-- the driver marking the open run for emit, which is the friction this example
-- prices.
close :: Ch -> Ch
close (_, open) = (Just open, open)

-- ---------------------------------------------------------------------------
-- encode and decode
-- ---------------------------------------------------------------------------

-- | Drive the machine by hand: commit per token, emit whatever the commit
-- closed, then one closing tick. The runner lane cannot do this —
-- 'Circuit.Machine.scan' and @fold@ take a 'Circuit.Machine.MooreT' and a list
-- and send no end marker.
encodeWith :: Mutant -> String -> [Run]
encodeWith m s = case map ord s of
  [] -> []
  (t : ts) -> go (initLeg t) ts
  where
    -- the machine's own legs, at (->)
    Body initLeg commitLeg emitLeg = rleWith m
    go c [] = case flush (close c) of
      Just (_, r) -> if m == DoubleClose then [r, r] else [r]
      Nothing -> []
    go c (i : is) =
      let c' = commitLeg (c, i)
       in case unNest (emitLeg c') of
            Just (c'', r) -> r : go c'' is
            Nothing -> go c' is
    flush c = if m == NoClose then Nothing else unNest (emitLeg c)

-- | Every run back to its characters. Total by construction, so the roundtrip
-- is the only claim that needs a file.
decode :: [Run] -> String
decode = concatMap (\(t, n) -> replicate n (chr t))

-- ---------------------------------------------------------------------------
-- rendering: one @token:count@ row per run, plus the encoded size
-- ---------------------------------------------------------------------------

render :: [Run] -> String
render = concatMap (uncurry (printf "%d:%d\n"))

-- | The independent grouping the transcript is checked against: consecutive
-- equal characters, in order, with no machine involved.
groupRuns :: String -> [Run]
groupRuns = map (\g -> case g of (c : _) -> (ord c, length g); [] -> (0, 0)) . group

-- ---------------------------------------------------------------------------
-- main
-- ---------------------------------------------------------------------------

data Opts = Opts
  { oMutant :: Mutant,
    oFile :: FilePath,
    oDump :: Bool
  }

parseArgs :: [String] -> Either String Opts
parseArgs = go (Opts NoMutant "input/rle.txt" False)
  where
    go o [] = Right o
    go o ("--mutant" : v : rest) = case v of
      "noclose" -> go (o {oMutant = NoClose}) rest
      "le" -> go (o {oMutant = LeExtend}) rest
      "twice" -> go (o {oMutant = DoubleClose}) rest
      _ -> Left ("unknown mutant: " <> v)
    go o ("--file" : v : rest) = go (o {oFile = v}) rest
    go o ("--dump" : rest) = go (o {oDump = True}) rest
    go _ (a : _) = Left ("unknown argument: " <> a)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> hPutStrLn stderr ("🔴 " <> err) >> exitFailure
    Right o -> do
      body <- readFile (oFile o)
      let runs = encodeWith (oMutant o) body
          back = decode runs
          independent = groupRuns body
          finalRun = case reverse independent of
            (r : _) -> r
            [] -> (0, 0)
      when (oDump o) $ putStr (render runs)
      uncurry (printf "file\t%s\tchars\t%d\truns\t%d\tfinal run\t%d:%d\n" (oFile o) (length body) (length independent)) finalRun
      printf "encoded size\t%d rows\t%d chars as @token:count@\n" (length runs) (length (render runs))
      case compare runs independent of
        EQ -> printf "transcript\tmatches an independent grouping\n"
        _ -> do
          hPutStrLn stderr "🔴 transcript differs from an independent grouping"
          reportFirst (render runs) (render independent)
          exitFailure
      case back == body of
        True -> printf "roundtrip\tdecode (encode f) == f, %d chars\n" (length back) >> exitSuccess
        False -> do
          printf "roundtrip\tFAILS: decoded %d chars, file has %d; tail lost %d\n" (length back) (length body) (length body - length back)
          exitFailure

reportFirst :: String -> String -> IO ()
reportFirst got want =
  let bad = [(i, g, w) | (i, (g, w)) <- zip [1 :: Int ..] (zip (lines got) (lines want)), g /= w]
   in case bad of
        [] -> hPutStrLn stderr (printf "  row count differs: %d vs %d" (length (lines got)) (length (lines want)))
        ((i, g, w) : _) -> hPutStrLn stderr (printf "  first difference at row %d:\n    got  %s\n    want %s" i g w)
