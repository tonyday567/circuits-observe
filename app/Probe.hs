{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Active probe: measure circuits constructs against golden baselines.
module Main where

import Circuit.Category (Category (..), (.>))
import Circuit.Channel (trace)
import Circuit.Ends (Ends (..), HasUnit (..), In (..), Out (..), close, companion, conjoint, emit)
import Circuit.Hyper (HyperF, pattern Hyper, invoke, lift, liftArr, observe, observeArr, push, pushArr, base, baseArr, runHyper)
import Circuit.Layer (run)
import Circuit.Loop (Loop (..))
import Circuit.Net (enrich, melt)
import Circuit.Process (Process (..), pattern P, scan, fold)
import Circuit.Meter (Meter (..))
import Circuit.Meter.Time (Nanos, ticks, timeX)
import Control.Arrow (Kleisli (..), runKleisli)
import Control.DeepSeq (NFData)
import Control.Exception (IOException, catch, evaluate, try)
import Control.Monad (replicateM, replicateM_, void, when)
import Data.List (foldl', scanl', sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Options.Applicative
import Prelude hiding (id, (.))
import System.IO (Handle, IOMode (ReadMode, WriteMode), hClose, hGetLine, hIsEOF, hPutStrLn, openFile)
import System.IO.Temp (withSystemTempFile)
import System.Exit (exitFailure)
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- Config
-- ---------------------------------------------------------------------------

data Mode = ModeSnippet String | ModeList
  deriving (Show, Eq)

data Config = Config
  { cfgMode :: Mode,
    cfgRuns :: Int,
    cfgLengths :: [Int],
    cfgQuantile :: Double,
    cfgRecord :: Bool,
    cfgGolden :: FilePath,
    cfgError :: Double,
    cfgWarn :: Double
  }

parseLengths :: Parser [Int]
parseLengths =
  option
    (eitherReader parseCommaInts)
    ( long "lengths" <> short 'L' <> value [] <> metavar "INT,INT,..."
        <> help "input sizes for scaling check (e.g. 100,200,500,1000)"
    )

parseCommaInts :: String -> Either String [Int]
parseCommaInts = mapM (readEither . dropWhile (== ' ')) . splitOn ','
  where
    splitOn _ "" = []
    splitOn c s =
      let (h, t) = break (== c) s
       in h : splitOn c (dropWhile (== c) t)
    readEither s = case reads s of [(n, "")] -> Right n; _ -> Left $ "not an int: " ++ s

configP :: Parser Config
configP =
  Config
    <$> ( flag' ModeList (long "list" <> help "list available snippets")
            <|> (ModeSnippet <$> option str (long "snippet" <> short 's' <> metavar "NAME" <> help "snippet to run"))
        )
    <*> option auto (long "runs" <> short 'n' <> value 100 <> metavar "INT" <> help "iterations per length (default 100)")
    <*> ( parseLengths
            <|> fmap (: []) (option auto (long "length" <> short 'l' <> value 1000 <> metavar "INT" <> help "single input size (default 1000)"))
        )
    <*> option auto (long "quantile" <> short 'q' <> value 0.5 <> metavar "DOUBLE" <> help "quantile (0.5=median, 0.1=p10 clean proxy)")
    <*> switch (long "record" <> short 'r' <> help "write golden file instead of checking")
    <*> option str (long "golden" <> short 'g' <> value "other/circuits-observe.golden" <> metavar "FILE" <> help "golden file path")
    <*> option auto (long "error" <> value 0.2 <> metavar "DOUBLE" <> help "error threshold (default 0.2)")
    <*> option auto (long "warn" <> value 0.05 <> metavar "DOUBLE" <> help "warning threshold (default 0.05)")

-- ---------------------------------------------------------------------------
-- Golden file I/O
-- ---------------------------------------------------------------------------

goldenKey :: String -> Int -> Int -> String
goldenKey name runs len = name ++ ":" ++ show runs ++ ":" ++ show len

readGolden :: FilePath -> IO (Map.Map String Nanos)
readGolden path = do
  contents <- readFile path
  let !m = Map.fromList
        [ (k, read v)
        | line <- lines contents,
          not (null line),
          let (k, ' ' : v) = break (== ' ') line
        ]
  evaluate (length m)
  pure m

readGoldenSafe :: FilePath -> IO (Map.Map String Nanos)
readGoldenSafe path = readGolden path `catch` \(_ :: IOException) -> pure Map.empty

writeGolden :: FilePath -> Map.Map String Nanos -> IO ()
writeGolden path m =
  writeFile path (unlines [k ++ " " ++ show v | (k, v) <- Map.toAscList m])

-- ---------------------------------------------------------------------------
-- Measurement primitives (re-exported from circuits-meter)
-- ---------------------------------------------------------------------------

-- | Quantile from a sorted list. q=0.5 → median, q=0.1 → p10.
quantile :: Double -> [Nanos] -> Nanos
quantile q xs =
  let sorted = sort xs
      idx = floor (q * fromIntegral (length sorted - 1))
  in sorted !! max 0 (min idx (length sorted - 1))

-- | Measure a pure function @runs@ times at length @len@, return quantile.
measurePure :: (NFData b) => Double -> Int -> (Int -> b) -> Int -> IO Nanos
measurePure q runs f len = do
  (ts, _) <- ticks runs f len
  pure (quantile q ts)

-- | Measure an IO action @runs@ times, return quantile.
measureIO :: Double -> Int -> IO a -> IO Nanos
measureIO q runs action = do
  ts <- replicateM runs $ do
    t0 <- runKleisli (start timeX) ()
    _ <- action
    dt <- runKleisli (stop timeX) t0
    pure dt
  pure (quantile q ts)

-- ---------------------------------------------------------------------------
-- Benchmark functions
-- ---------------------------------------------------------------------------

-- * Hyper encoding

hyperRoundTrip :: Int -> Int
hyperRoundTrip n = go n 0
  where
    go 0 acc = acc
    go i acc = go (i - 1) (observe (lift (+1) :: HyperF (->) Int Int) acc)
{-# NOINLINE hyperRoundTrip #-}

hyperPushChain :: Int -> Int
hyperPushChain n = observe (go n (base 0)) n
  where
    go 0 h = push (+1) h
    go i h = go (i - 1) (push (+1) h)
{-# NOINLINE hyperPushChain #-}

hyperCompose :: Int -> Int
hyperCompose n = observe (go n) 0
  where
    go 0 = lift (+1)
    go i = go (i - 1) . lift (+1)
{-# NOINLINE hyperCompose #-}

hyperNest :: Int -> Int
hyperNest n = go n (lift (+1))
  where
    go 0 h = observe h 0
    go i h = go (i - 1) (Hyper $ \k -> invoke h k)
{-# NOINLINE hyperNest #-}

hyperRun :: Int -> Int
hyperRun n = go n 0
  where
    go 0 acc = acc
    go i acc = go (i - 1) (runHyper (Hyper $ \k -> invoke k (Hyper (const (acc + 1)))))
{-# NOINLINE hyperRun #-}

directCompose :: Int -> Int
directCompose n = go n 0
  where
    go 0 x = x + 1
    go i x = go (i - 1) (x + 1)
{-# NOINLINE directCompose #-}

-- * Traced — lazy knot trace

traceLazyKnot :: Int -> Int
traceLazyKnot n = head $ drop n (trace step ())
  where
    step :: ([Int], ()) -> ([Int], [Int])
    step (ns, ()) = (0 : map (+1) ns, ns)
{-# NOINLINE traceLazyKnot #-}

directKnot :: Int -> Int
directKnot n = head $ drop n ns
  where
    ~(ns, _) = (0 : map (+1) ns, ())
{-# NOINLINE directKnot #-}

-- * Loop — free traced monoidal category

loopLift :: Int -> Int
loopLift n = go n 0
  where
    go 0 acc = acc
    go i acc = go (i - 1) (run (Lift (+1) :: Loop (,) (->) Int Int) acc)
{-# NOINLINE loopLift #-}

loopKnot :: Int -> Int
loopKnot n = head $ drop n (run knot ())
  where
    step :: ([Int], ()) -> ([Int], [Int])
    step (ns, ()) = (0 : map (+1) ns, ns)
    knot :: Loop (,) (->) () [Int]
    knot = Knot step
{-# NOINLINE loopKnot #-}

loopCompose :: Int -> Int
loopCompose n = run (go n :: Loop (,) (->) Int Int) 0
  where
    go :: Int -> Loop (,) (->) Int Int
    go 0 = Lift (+1)
    go i = go (i - 1) . Lift (+1)
{-# NOINLINE loopCompose #-}

-- * Net — free traced PROP with bimonoid

netRoundTrip :: Int -> Int
netRoundTrip n = go n 0
  where
    go 0 acc = acc
    go i acc = go (i - 1) (run (melt (enrich (Lift (+1) :: Loop (,) (->) Int Int)) :: Loop (,) (->) Int Int) acc)
{-# NOINLINE netRoundTrip #-}

-- * Layer — free construction interface

layerCompose :: Int -> Int
layerCompose n = run (go n :: Loop (,) (->) Int Int) 0
  where
    go :: Int -> Loop (,) (->) Int Int
    go 0 = Lift (+1)
    go i = Lift (+1) .> go (i - 1)
{-# NOINLINE layerCompose #-}

-- * Process — Moore machine benchmarks

processScan :: [Int] -> [Int]
processScan = scan (P id (+) id)
{-# NOINLINE processScan #-}

processFold :: [Int] -> Maybe Int
processFold = fold (P id (+) id)
{-# NOINLINE processFold #-}

directScan :: [Int] -> [Int]
directScan = scanl' (+) 0
{-# NOINLINE directScan #-}

directFold :: [Int] -> Int
directFold = foldl' (+) 0
{-# NOINLINE directFold #-}

-- * Ends — channel end benchmarks

endsOpen :: Int -> Int
endsOpen n = go n 0
  where
    go 0 acc = acc
    go i acc = let _ = open :: Ends (->) () () in go (i - 1) (acc + 1)
{-# NOINLINE endsOpen #-}

endsClose :: Int -> Int
endsClose n = go n 0
  where
    e = open :: Ends (->) () ()
    go 0 acc = acc
    go i acc = close (conjoint e) (companion e) () `seq` go (i - 1) (acc + 1)
{-# NOINLINE endsClose #-}

endsEmit :: Int -> Int
endsEmit n = go n 0
  where
    e = open :: Ends (->) () ()
    go 0 acc = acc
    go i acc = emit (companion e) (conjoint e) () `seq` go (i - 1) (acc + 1)
{-# NOINLINE endsEmit #-}

endsCommit :: Int -> Int
endsCommit n = go n 0
  where
    e = open :: Ends (->) () ()
    go 0 acc = acc
    go i acc = commit (conjoint e) (companion e) () `seq` go (i - 1) (acc + 1)
{-# NOINLINE endsCommit #-}

-- * Words — resource acquisition and Either loop

wordsLoop :: Int -> IO Int
wordsLoop n = withSystemTempFile "words-bench" $ \fp h -> do
  replicateM_ n (hPutStrLn h (show (n :: Int)))
  hClose h
  (_, acc) <- runKleisli (run pipeline) fp
  pure (length acc)
  where
    openf :: Loop t (Kleisli IO) FilePath Handle
    openf = Lift (Kleisli (flip openFile ReadMode))
    readAll :: Loop Either (Kleisli IO) Handle (Handle, [String])
    readAll = Knot (Kleisli step)
      where
        step (Left (h, acc)) = do
          done <- hIsEOF h
          if done
            then pure (Right (h, acc))
            else do
              line <- hGetLine h
              pure (Left (h, line : acc))
        step (Right h) = pure (Left (h, []))
    pipeline :: Loop Either (Kleisli IO) FilePath (Handle, [String])
    pipeline = openf .> readAll .> Lift (Kleisli (\(h, acc) -> hClose h >> pure (h, acc)))
{-# NOINLINE wordsLoop #-}

wordsDirect :: Int -> IO Int
wordsDirect n = withSystemTempFile "words-direct" $ \fp h -> do
  replicateM_ n (hPutStrLn h (show (n :: Int)))
  hClose h
  h2 <- openFile fp ReadMode
  let go acc = do
        done <- hIsEOF h2
        if done then pure acc
        else do line <- hGetLine h2; go (line : acc)
  acc <- go []
  hClose h2
  pure (length acc)
{-# NOINLINE wordsDirect #-}

-- * Kleisli IO variants — monadic overhead

kLoopLift :: Int -> IO Int
kLoopLift n = go n 0
  where
    go 0 acc = pure acc
    go i acc = runKleisli (run (Lift (Kleisli (pure . (+1))) :: Loop (,) (Kleisli IO) Int Int)) acc >>= go (i - 1)
{-# NOINLINE kLoopLift #-}

kLoopKnot :: Int -> IO Int
kLoopKnot n = go n 0
  where
    step :: Either (Int, ()) () -> IO (Either (Int, ()) Int)
    step (Right ()) = pure (Left (0, ()))
    step (Left (acc, ())) = pure (Right (acc + 1))
    knot = Knot (Kleisli step) :: Loop Either (Kleisli IO) () Int
    go 0 acc = pure acc
    go i acc = runKleisli (run knot) () >>= go (i - 1)
{-# NOINLINE kLoopKnot #-}

kHyperPush :: Int -> IO Int
kHyperPush n = do
  let h = go n (baseArr (0 :: Int)) :: HyperF (Kleisli IO) Int Int
  observeArr h n
  where
    go 0 h' = pushArr (Kleisli (pure . (+1))) h'
    go i h' = go (i - 1) (pushArr (Kleisli (pure . (+1))) h')
{-# NOINLINE kHyperPush #-}

kHyperCompose :: Int -> IO Int
kHyperCompose n = do
  let h = go n :: HyperF (Kleisli IO) Int Int
  observeArr h 0
  where
    go 0 = liftArr (Kleisli (pure . (+1)))
    go i = go (i - 1) . liftArr (Kleisli (pure . (+1)))
{-# NOINLINE kHyperCompose #-}

kDirect :: Int -> IO Int
kDirect n = go n 0
  where
    step = pure . (+1)
    go 0 acc = pure acc
    go i acc = step acc >>= go (i - 1)
{-# NOINLINE kDirect #-}

-- ---------------------------------------------------------------------------
-- Snippet wrappers
-- ---------------------------------------------------------------------------

buildList :: Int -> [Int]
buildList n = go n []
  where go 0 acc = acc; go i acc = go (i - 1) (i : acc)
{-# NOINLINE buildList #-}

-- Hyper snippets

snippetHyperRoundTrip :: Int -> Config -> IO Nanos
snippetHyperRoundTrip len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) hyperRoundTrip len

snippetHyperPushChain :: Int -> Config -> IO Nanos
snippetHyperPushChain len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) hyperPushChain len

snippetHyperCompose :: Int -> Config -> IO Nanos
snippetHyperCompose len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) hyperCompose len

snippetHyperNest :: Int -> Config -> IO Nanos
snippetHyperNest len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) hyperNest len

snippetHyperRun :: Int -> Config -> IO Nanos
snippetHyperRun len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) hyperRun len

snippetDirectCompose :: Int -> Config -> IO Nanos
snippetDirectCompose len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) directCompose len

-- Circuits component snippets

snippetTraceLazyKnot :: Int -> Config -> IO Nanos
snippetTraceLazyKnot len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) traceLazyKnot len

snippetDirectKnot :: Int -> Config -> IO Nanos
snippetDirectKnot len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) directKnot len

snippetLoopLift :: Int -> Config -> IO Nanos
snippetLoopLift len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) loopLift len

snippetLoopKnot :: Int -> Config -> IO Nanos
snippetLoopKnot len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) loopKnot len

snippetLoopCompose :: Int -> Config -> IO Nanos
snippetLoopCompose len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) loopCompose len

snippetNetRoundTrip :: Int -> Config -> IO Nanos
snippetNetRoundTrip len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) netRoundTrip len

snippetLayerCompose :: Int -> Config -> IO Nanos
snippetLayerCompose len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) layerCompose len

-- Process snippets

snippetProcessScan :: Int -> Config -> IO Nanos
snippetProcessScan len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) (last . processScan . buildList) len

snippetProcessFold :: Int -> Config -> IO Nanos
snippetProcessFold len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) (maybe 0 id . processFold . buildList) len

snippetDirectScan :: Int -> Config -> IO Nanos
snippetDirectScan len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) (last . directScan . buildList) len

snippetDirectFold :: Int -> Config -> IO Nanos
snippetDirectFold len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) (directFold . buildList) len

-- Ends snippets

snippetEndsOpen :: Int -> Config -> IO Nanos
snippetEndsOpen len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) endsOpen len

snippetEndsClose :: Int -> Config -> IO Nanos
snippetEndsClose len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) endsClose len

snippetEndsEmit :: Int -> Config -> IO Nanos
snippetEndsEmit len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) endsEmit len

snippetEndsCommit :: Int -> Config -> IO Nanos
snippetEndsCommit len cfg = measurePure (cfgQuantile cfg) (cfgRuns cfg) endsCommit len

-- Words IO snippets

snippetWordsLoop :: Int -> Config -> IO Nanos
snippetWordsLoop len cfg = measureIO (cfgQuantile cfg) (cfgRuns cfg) (wordsLoop len)

snippetWordsDirect :: Int -> Config -> IO Nanos
snippetWordsDirect len cfg = measureIO (cfgQuantile cfg) (cfgRuns cfg) (wordsDirect len)

-- Kleisli IO snippets

snippetKLoopLift :: Int -> Config -> IO Nanos
snippetKLoopLift len cfg = measureIO (cfgQuantile cfg) (cfgRuns cfg) (kLoopLift len)

snippetKLoopKnot :: Int -> Config -> IO Nanos
snippetKLoopKnot len cfg = measureIO (cfgQuantile cfg) (cfgRuns cfg) (kLoopKnot len)

snippetKHyperPush :: Int -> Config -> IO Nanos
snippetKHyperPush len cfg = measureIO (cfgQuantile cfg) (cfgRuns cfg) (kHyperPush len)

snippetKHyperCompose :: Int -> Config -> IO Nanos
snippetKHyperCompose len cfg = measureIO (cfgQuantile cfg) (cfgRuns cfg) (kHyperCompose len)

snippetKDirect :: Int -> Config -> IO Nanos
snippetKDirect len cfg = measureIO (cfgQuantile cfg) (cfgRuns cfg) (kDirect len)

-- ---------------------------------------------------------------------------
-- Snippet registry
-- ---------------------------------------------------------------------------

data Snippet = Snippet
  { snName :: String,
    snDesc :: String,
    snMeasure :: Int -> Config -> IO Nanos
  }

snippets :: [Snippet]
snippets =
  [ -- Hyper encoding
    Snippet "hyperRoundTrip" "Hyper — lift + observe round-trip" snippetHyperRoundTrip,
    Snippet "hyperPushChain" "Hyper — push chain of N functions" snippetHyperPushChain,
    Snippet "hyperCompose" "Hyper — compose N hyperfunctions" snippetHyperCompose,
    Snippet "hyperNest" "Hyper — nested final encoding (no lift/push)" snippetHyperNest,
    Snippet "hyperRun" "Hyper — runHyper lazy knot" snippetHyperRun,
    Snippet "directCompose" "direct — compose N functions (baseline)" snippetDirectCompose,
    -- circuits components
    Snippet "traceLazyKnot" "Traced (,) — lazy knot trace" snippetTraceLazyKnot,
    Snippet "directKnot" "Traced (,) — direct lazy knot (no trace)" snippetDirectKnot,
    Snippet "loopLift" "Loop — Lift + run round-trip" snippetLoopLift,
    Snippet "loopKnot" "Loop — Knot + run round-trip" snippetLoopKnot,
    Snippet "loopCompose" "Loop — compose N Lifts with (.) and run" snippetLoopCompose,
    Snippet "netRoundTrip" "Net — enrich + melt round-trip" snippetNetRoundTrip,
    Snippet "layerCompose" "Layer — compose N with .> and run" snippetLayerCompose,
    -- Process
    Snippet "processScan" "Process — scan (P id (+) id)" snippetProcessScan,
    Snippet "processFold" "Process — fold (P id (+) id)" snippetProcessFold,
    Snippet "directScan" "direct — scanl' (+) 0" snippetDirectScan,
    Snippet "directFold" "direct — foldl' (+) 0" snippetDirectFold,
    -- Ends
    Snippet "endsOpen" "Ends — open unit pair" snippetEndsOpen,
    Snippet "endsClose" "Ends — close unit pair" snippetEndsClose,
    Snippet "endsEmit" "Ends — emit (one-sided)" snippetEndsEmit,
    Snippet "endsCommit" "Ends — commit (one-sided)" snippetEndsCommit,
    -- Words IO
    Snippet "wordsLoop" "Words — Loop Either (Kleisli IO) read loop" snippetWordsLoop,
    Snippet "wordsDirect" "direct — open/read/close IO" snippetWordsDirect,
    -- Kleisli IO
    Snippet "kLoopLift" "Kleisli — Loop Lift + run" snippetKLoopLift,
    Snippet "kLoopKnot" "Kleisli — Loop Knot + run (Either trace)" snippetKLoopKnot,
    Snippet "kHyperPush" "Kleisli — Hyper push chain" snippetKHyperPush,
    Snippet "kHyperCompose" "Kleisli — Hyper composition chain" snippetKHyperCompose,
    Snippet "kDirect" "Kleisli — manual bind loop (baseline)" snippetKDirect
  ]

-- ---------------------------------------------------------------------------
-- Scaling summary
-- ---------------------------------------------------------------------------

scalingSummary :: [(Int, Nanos)] -> String
scalingSummary [] = ""
scalingSummary pts =
  let nsPerElem = [(l, fromIntegral t / fromIntegral l :: Double) | (l, t) <- pts, l > 0]
      vals = map snd nsPerElem
      mn = minimum vals
      mx = maximum vals
      spread = if mn > 0 then (mx - mn) / mn else 0
      avg = sum vals / fromIntegral (length vals)
  in if length vals < 2
    then ""
    else printf "  ns/elem: %.2f–%.2f (avg %.2f, spread %.0f%%)" mn mx avg (spread * 100)

-- ---------------------------------------------------------------------------
-- Run
-- ---------------------------------------------------------------------------

runCheck :: Config -> Snippet -> IO ()
runCheck cfg sn = do
  let runs = cfgRuns cfg
      lens = cfgLengths cfg
      modeName = snName sn

  if cfgRecord cfg
    then putStrLn $ "recording: " ++ modeName ++ " (runs=" ++ show runs ++ ")"
    else putStrLn $ "checking: " ++ modeName ++ " (runs=" ++ show runs ++ ")"

  printf "  %-8s %10s\n" ("length" :: String) ("time" :: String)
  printf "  %-8s %10s\n" ("------" :: String) ("----" :: String)

  results <- mapM (\len -> do
    let key = goldenKey modeName runs len
    actual <- snMeasure sn len cfg
    if cfgRecord cfg
      then do
        existing <- readGoldenSafe (cfgGolden cfg)
        let updated = Map.insert key actual existing
        writeGolden (cfgGolden cfg) updated
        printf "  %-8d %7s ns  (recorded)\n" len (show actual)
        pure (len, actual)
      else do
        existing <- readGolden (cfgGolden cfg)
        case Map.lookup key existing of
          Nothing -> do
            printf "  %-8d %7s ns  no golden\n" len (show actual)
            pure (len, actual)
          Just expected -> do
            let ratio = fromIntegral actual / fromIntegral expected :: Double
                change = (ratio - 1) * 100
                sign = if change >= 0 then "+" else ""
                status
                  | ratio > 1 + cfgError cfg = "ERROR"
                  | ratio > 1 + cfgWarn cfg = "WARNING"
                  | otherwise = "OK"
            printf "  %-8d %7s ns  (golden %7s ns, %s%d%%) %s\n" len (show actual) (show expected) sign (round change :: Int) status
            pure (len, actual)
    ) lens

  when (length lens > 1) $ do
    putStrLn ""
    putStrLn $ scalingSummary results

  putStrLn ""

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  cfg <- execParser (info (configP <**> helper) (fullDesc <> header "circuits-observe probe"))

  when (null (cfgLengths cfg)) $ do
    putStrLn "error: no length specified (use --length or --lengths)"
    exitFailure

  case cfgMode cfg of
    ModeList -> do
      putStrLn "available snippets:"
      mapM_ (\sn -> printf "  %-15s — %s\n" (snName sn) (snDesc sn)) snippets
    ModeSnippet name -> case filter ((== name) . snName) snippets of
      [] -> putStrLn $ "snippet not found: " ++ name ++ "\nuse --list to see available snippets"
      (sn : _) -> runCheck cfg sn
