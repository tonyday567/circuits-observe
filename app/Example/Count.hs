{-# LANGUAGE BlockArguments #-}

-- | example-count ⟜ counting a corpus through the bimonoid.
--
-- Card ⟜ ~/coffee/loom/circuit-examples.md §example 1 (restart wave, 6 Nov 2026).
--
-- A count is the universal map into the free commutative monoid: one copy per
-- token, one merge per fan-in, zero where nothing arrives. The rows are the
-- library's own — 'SigCopy', 'SigDiscard', 'SigMerge' over a 'Net' — and only
-- the shape of the merge tree varies between the three shapes below.
--
-- Default run ⟜ witness. Every shape renders the reference transcript byte for
-- byte. @--shape@ selects a shape, @--mutant@ plants a defect that must make
-- the witness fail, @--measure@ times the shapes against the ordinary spellings.
module Example.Count
  ( Shape (..),
    Mutant (..),
    shapeLeft,
    shapeTree,
    shapeShard,
    countTokens,
    mergeRowFor,
    copyRow,
    discardRow,
    countWith,
    render,
    main,
  )
where

import Circuit.Bimonoid (Copy (..), Discard (..), Merge (..), SigCopy (..), SigDiscard (..), SigMerge (..), Zero (..))
import Circuit.Category ((.>))
import Circuit.Net (Net, SigPar (..))
import Circuit.Syntax (Syntax (..), run, (:+:) (..))
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.List (group, sort)
import Data.Map.Strict qualified as Map
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- the channel: a count map, and the four instances the menu does not carry
-- ---------------------------------------------------------------------------

-- | The counting channel. A newtype rather than four orphan instances on
-- @Map String Int@; the price is four instances either way, which is the
-- friction this example exists to price.
newtype Counts = Counts (Map.Map String Int)
  deriving (Eq, Show)

instance Merge (,) (->) Counts where
  merge (Counts a, Counts b) = Counts (Map.unionWith (+) a b)

instance Zero (,) (->) Counts where
  zero _ = Counts Map.empty

instance Copy (,) (->) Counts where
  copy c = (c, c)

instance Discard (,) (->) Counts where
  discard _ = ()

-- ---------------------------------------------------------------------------
-- the rows, as the library spells them
-- ---------------------------------------------------------------------------

-- | One token becomes its singleton count.
singleton :: Net (,) (->) String Counts
singleton = Lift (\t -> Counts (Map.singleton t 1))

-- | The signature is
-- @SigCompose :+: SigPar :+: SigSwap :+: SigCopy :+: SigDiscard :+: SigMerge
-- :+: SigZero@, so a structural row is an 'Oper' at a fixed injection depth.
copyRowAt :: (Copy (,) (->) a) => Net (,) (->) a (a, a)
copyRowAt = Oper (R (R (R (L SigCopy))))

-- | Parallel composition on 'Net' is the 'SigPar' row; 'Circuits.Tensor.tensor'
-- is not available at 'Net' itself, which is its own legibility price.
parNet :: Net (,) (->) a b -> Net (,) (->) c d -> Net (,) (->) (a, c) (b, d)
parNet f g = Oper (R (L (SigPar f g)))

copyRow :: Net (,) (->) Counts (Counts, Counts)
copyRow = copyRowAt

discardRowAt :: (Discard (,) (->) a) => Net (,) (->) a ()
discardRowAt = Oper (R (R (R (R (L SigDiscard)))))

discardRow :: Net (,) (->) Counts ()
discardRow = discardRowAt

mergeRow :: Net (,) (->) (Counts, Counts) Counts
mergeRow = Oper (R (R (R (R (R (L SigMerge))))))

-- | A merge whose operation is chosen at the value level. The default is the
-- 'SigMerge' row above; the mutant is a lift, because the row's operation is
-- fixed by the 'Merge' instance and is not a parameter — see the card's
-- friction note. A mutant expressed as a second instance would be a second
-- channel type, not a second value.
mergeRowFor :: Mutant -> Net (,) (->) (Counts, Counts) Counts
mergeRowFor NoMutant = mergeRow
mergeRowFor Union = Lift (\(Counts a, Counts b) -> Counts (Map.union a b))
mergeRowFor KeyShard = mergeRow

-- | One token into a running count: the token is lifted to its singleton and
-- merged on the right wire.
stepOf :: Net (,) (->) String Counts -> Net (,) (->) (Counts, String) Counts
stepOf f = parNet (Lift (id :: Counts -> Counts)) f .> mergeRow

-- ---------------------------------------------------------------------------
-- shapes
-- ---------------------------------------------------------------------------

data Shape = LeftFold | Tree | Shard
  deriving (Eq, Show)

data Mutant = NoMutant | Union | KeyShard
  deriving (Eq, Show)

countTokens :: (Counts -> Counts -> Counts) -> [Counts] -> Counts
countTokens f = foldl' f (Counts Map.empty)

mergeVia :: Mutant -> Counts -> Counts -> Counts
mergeVia Union (Counts a) (Counts b) = Counts (Map.union a b)
mergeVia _ (Counts a) (Counts b) = Counts (Map.unionWith (+) a b)

-- | Left fold ⟜ one token at a time, merging into the accumulator: the same
-- merge operation as the tree, with the corpus's own length as its depth.
shapeLeft :: Mutant -> [String] -> Counts
shapeLeft m =
  foldl' (\acc t -> mergeVia m acc (run singleton t)) (Counts Map.empty)

-- | Balanced tree ⟜ singleton counts merged pairwise, halving each round, so
-- the fan-in depth is log2 of the corpus rather than the corpus.
shapeTree :: Mutant -> [String] -> Counts
shapeTree m toks = rounds (map (run singleton) toks)
  where
    rounds [] = Counts Map.empty
    rounds [c] = c
    rounds cs = rounds (pairUp cs)
    pairUp (a : b : rest) = mergeVia m a b : pairUp rest
    pairUp rest = rest

-- | Sharded fan-out ⟜ every token is copied, one copy enters the shard that
-- owns it and the other is discarded by 'discardRow'; each shard counts with a
-- tree and the two totals merge at one top wire. The 'KeyShard' mutant feeds
-- both copies into a shard, so a token is counted twice.
shapeShard :: Mutant -> [String] -> Counts
shapeShard m toks =
  let (as, bs) = splitAt (length toks `div` 2) toks
      leftStep = stepOf (copyTo TakeFirst)
      rightStep = stepOf (copyTo TakeSecond)
      mutantStep = stepOf (copyRowAt .> parNet singleton singleton .> mergeRow)
      ca = foldl' (curry (run (if m == KeyShard then mutantStep else leftStep))) (Counts Map.empty) as
      cb = foldl' (curry (run rightStep)) (Counts Map.empty) bs
   in mergeVia m ca cb
  where
    copyTo :: Side -> Net (,) (->) String Counts
    copyTo TakeFirst = copyRowAt .> parNet singleton discardRowAt .> Lift fst
    copyTo TakeSecond = copyRowAt .> parNet discardRowAt singleton .> Lift snd

data Side = TakeFirst | TakeSecond
  deriving (Eq)

-- | All three shapes agree on the counts; each is rendered identically.
countWith :: Shape -> Mutant -> [String] -> Counts
countWith s m = case s of
  LeftFold -> shapeLeft m
  Tree -> shapeTree m
  Shard -> shapeShard m

-- ---------------------------------------------------------------------------
-- rendering: uniq -c's own format, so the witness can be byte-identical
-- ---------------------------------------------------------------------------

-- | @%4d %s@ per row, ascending by token — i.e. exactly what macOS
-- @LC_ALL=C sort … | uniq -c@ prints. The card asks for @key<TAB>count@; that
-- is not what @uniq -c@ emits, so the witness would not be byte-identical.
render :: Counts -> String
render (Counts m) = concat [printf "%4d %s\n" n k | (k, n) <- Map.toAscList m]

-- ---------------------------------------------------------------------------
-- timing
-- ---------------------------------------------------------------------------

timeIt :: IO a -> IO (Integer, a)
timeIt act = do
  t0 <- getCPUTime
  r <- act
  t1 <- getCPUTime
  pure (t1 - t0, r)

-- ---------------------------------------------------------------------------
-- main
-- ---------------------------------------------------------------------------

data Opts = Opts
  { oShape :: Shape,
    oMutant :: Mutant,
    oInput :: FilePath,
    oRef :: FilePath,
    oRepeat :: Int,
    oMeasure :: Bool
  }

parseArgs :: [String] -> Either String Opts
parseArgs = go (Opts LeftFold NoMutant "input/from.txt" "input/from.reference.txt" 128 False)
  where
    go o [] = Right o
    go o ("--shape" : v : rest) = case v of
      "left" -> go (o {oShape = LeftFold}) rest
      "tree" -> go (o {oShape = Tree}) rest
      "shard" -> go (o {oShape = Shard}) rest
      _ -> Left ("unknown shape: " <> v)
    go o ("--mutant" : v : rest) = case v of
      "union" -> go (o {oMutant = Union}) rest
      "keyshard" -> go (o {oMutant = KeyShard}) rest
      _ -> Left ("unknown mutant: " <> v)
    go o ("--input" : v : rest) = go (o {oInput = v}) rest
    go o ("--reference" : v : rest) = go (o {oRef = v}) rest
    go o ("--measure" : rest) = go (o {oMeasure = True}) rest
    go o ("--repeat" : v : rest) = case reads v of
      [(n, "")] -> go (o {oRepeat = n}) rest
      _ -> Left ("bad repeat: " <> v)
    go _ (a : _) = Left ("unknown argument: " <> a)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> hPutStrLn stderr ("🔴 " <> err) >> exitFailure
    Right o -> do
      body <- readFile (oInput o)
      let toks = lines body
      if oMeasure o then measure (oRepeat o) toks else witness o toks

witness :: Opts -> [String] -> IO ()
witness o toks = do
  want <- readFile (oRef o)
  let got = render (countWith (oShape o) (oMutant o) toks)
  if got == want
    then putStr got >> exitSuccess
    else do
      putStr got
      hPutStrLn stderr "🔴 transcript differs from the reference"
      reportFirst got want
      exitFailure

reportFirst :: String -> String -> IO ()
reportFirst got want =
  let bad = [(i, g, w) | (i, (g, w)) <- zip [1 :: Int ..] (zip (lines got) (lines want)), g /= w]
   in case bad of
        [] -> hPutStrLn stderr (printf "  row count differs: %d vs %d" (length (lines got)) (length (lines want)))
        ((i, g, w) : _) -> hPutStrLn stderr (printf "  first difference at row %d:\n    got  %s\n    want %s" i g w)

-- | Cost arm. The pinned corpus is 731 tokens, which is below this box's timer
-- resolution, so the cost arm repeats it: the witness stays on the pinned
-- corpus, the timing runs on @repeat@ copies and reports per token.
--
-- Each sample drops one token from its own input, so no sample can share a
-- thunk with another and the compiler cannot measure one computation five
-- times; that error produced five zero readings before it was caught.
measure :: Int -> [String] -> IO ()
measure reps pinned = do
  let toks = concat (replicate reps pinned)
      n = length toks
      arm f = minimum <$> mapM (\i -> fst <$> timeIt (evaluate (length (f (take (n - i) toks))))) [0 .. 4]
  printf "pinned tokens\t%d\trepeat\t%d\tmeasured tokens\t%d\n" (length pinned) reps n
  forM_ [LeftFold, Tree, Shard] \s -> do
    ns <- arm (render . countWith s NoMutant)
    printf "%-9s\t%8.3f ms\t%12.0f tokens/s\n" (show s) (fromIntegral ns / 1e9 :: Double) (rate ns n)
  nsMap <- arm (show . (\ts -> foldl' (\m t -> Map.insertWith (+) t 1 m) Map.empty ts :: Map.Map String Int))
  printf "%-9s\t%8.3f ms\t%12.0f tokens/s\n" "mapfold" (fromIntegral nsMap / 1e9 :: Double) (rate nsMap n)
  nsSort <-
    arm
      ( show
          . map (\g -> case g of (x : _) -> (x, length g); [] -> ("", 0))
          . group
          . sort
      )
  printf "%-9s\t%8.3f ms\t%12.0f tokens/s\n" "sortuniq" (fromIntegral nsSort / 1e9 :: Double) (rate nsSort n)

rate :: Integer -> Int -> Double
rate picoseconds n = fromIntegral n / (fromIntegral picoseconds / 1e12 :: Double)
