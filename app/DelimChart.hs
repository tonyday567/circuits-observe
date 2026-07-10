-- | Chart the Traced Either trade-off: pure recursion vs Kleisli IO delimited
-- continuations across iteration counts. Outputs CSV data and a simple SVG line
-- chart so we can see where the cost actually lives.
module Main where

import Circuit
import Circuit.Meter (Meter, both)
import Circuit.Meter.Space (Bytes, allocX)
import Circuit.Meter.Stopwatch (meterItN)
import Circuit.Meter.Time (Nanos, timeX)
import Control.Arrow (Kleisli (..))
import Control.Category ((.))
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Data.Bifunctor (bimap)
import Data.List (intercalate)
import Numeric (showFFloat, showGFloat)
import PerfCircuits.Helpers (totalAlloc, totalTime)
import Prelude hiding (id, (.))

-- ---------------------------------------------------------------------------
-- Workloads
-- ---------------------------------------------------------------------------

stepPure :: Int -> Int -> Either Int Int
stepPure limit n
  | n < limit = Left (n + 1)
  | otherwise = Right n

countPure :: Int -> Int -> Int
countPure limit = trace (either (stepPure limit) (stepPure limit))
{-# NOINLINE countPure #-}

stepIO :: Int -> Int -> IO (Either Int Int)
stepIO limit n
  | n < limit = pure (Left (n + 1))
  | otherwise = pure (Right n)

countIO :: Int -> Int -> IO Int
countIO limit = runKleisli (trace (Kleisli body))
  where
    body (Left n) = stepIO limit n
    body (Right n) = stepIO limit n
{-# NOINLINE countIO #-}

-- ---------------------------------------------------------------------------
-- Measurement
-- ---------------------------------------------------------------------------

meterBoth :: Meter (Kleisli IO) (Nanos, Bytes) (Nanos, Bytes)
meterBoth = both timeX allocX

-- | Time and allocation for the pure recursive loop.
benchPure :: Int -> IO (Nanos, Bytes)
benchPure limit = do
  (_, ws) <- runKleisli (run pipeline) (countPure limit, 0)
  pure (totalTime ws, totalAlloc ws)
  where
    pipeline = meterItN 100 meterBoth "total" (Kleisli (\(g, n) -> evaluate (force (g n))))

-- | Time and allocation for the Kleisli IO delimited-continuation loop.
benchIO :: Int -> IO (Nanos, Bytes)
benchIO limit = do
  (_, ws) <- runKleisli (run pipeline) (countIO limit, 0)
  pure (totalTime ws, totalAlloc ws)
  where
    pipeline = meterItN 100 meterBoth "total" (Kleisli (\(g, n) -> g n >>= evaluate . force))

sizes :: [Int]
sizes = [1000, 5000, 10000, 20000, 50000, 100000]

-- ---------------------------------------------------------------------------
-- Minimal SVG line chart
-- ---------------------------------------------------------------------------

data Series = Series
  { seriesName :: String,
    seriesColor :: String,
    seriesPoints :: [(Double, Double)]
  }

svgChart :: String -> String -> String -> (Double -> String) -> (Double -> String) -> [Series] -> [Double] -> [Double] -> String
svgChart title xlabel ylabel fmtX fmtY series xs ys =
  let width = 640.0 :: Double
      height = 480.0 :: Double
      marginL = 80.0 :: Double
      marginR = 40.0 :: Double
      marginT = 60.0 :: Double
      marginB = 80.0 :: Double
      plotW = width - marginL - marginR
      plotH = height - marginT - marginB
      xMin = minimum xs
      xMax = maximum xs
      yMin = minimum ys
      yMax = maximum ys
      xRange = max (xMax - xMin) 1e-9
      yRange = max (yMax - yMin) 1e-9
      scaleX x = marginL + (x - xMin) / xRange * plotW
      scaleY y = height - marginB - (y - yMin) / yRange * plotH
      xGrid = [xMin, xMin + xRange / (5 :: Double) .. xMax + 1e-9]
      yGrid = [yMin, yMin + yRange / (5 :: Double) .. yMax + 1e-9]
      gridLines =
        concatMap (\x -> let sx = scaleX x in line gridColor 1.0 sx (height - marginB) sx marginT) xGrid
          <> concatMap (\y -> let sy = scaleY y in line gridColor 1.0 marginL sy (width - marginR) sy) yGrid
      axes =
        line "#333" 2.0 marginL (height - marginB) (width - marginR) (height - marginB)
          <> line "#333" 2.0 marginL (height - marginB) marginL marginT
      xLabels = concatMap (\x -> text (scaleX x) (height - marginB + 25.0) (fmtX x)) xGrid
      yLabels = concatMap (\y -> text (marginL - 10.0) (scaleY y) (fmtY y)) yGrid
      seriesLines = concatMap (renderSeries scaleX scaleY) series
      legendItems = zipWith (\(i :: Int) s -> legendItem (width - marginR - 180.0) (marginT + 20.0 + fromIntegral i * 22.0) s) [(0 :: Int) ..] series
   in "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
        <> "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\""
        <> show width
        <> "\" height=\""
        <> show height
        <> "\">\n"
        <> "<rect width=\"100%\" height=\"100%\" fill=\"white\"/>\n"
        <> titleText (width / 2.0) 35.0 title
        <> axisLabel (width / 2.0) (height - 20.0) xlabel
        <> axisLabelRotated 25.0 (height / 2.0) ylabel
        <> gridLines
        <> axes
        <> xLabels
        <> yLabels
        <> seriesLines
        <> concat legendItems
        <> "</svg>\n"
  where
    line :: String -> Double -> Double -> Double -> Double -> Double -> String
    line color width' x1 y1 x2 y2 =
      "<line x1=\""
        <> showFFloat (Just 2) x1 ""
        <> "\" y1=\""
        <> showFFloat (Just 2) y1 ""
        <> "\" x2=\""
        <> showFFloat (Just 2) x2 ""
        <> "\" y2=\""
        <> showFFloat (Just 2) y2 ""
        <> "\" stroke=\""
        <> color
        <> "\" stroke-width=\""
        <> showFFloat (Just 1) width' "\"/>\n"
    text :: Double -> Double -> String -> String
    text x y str =
      "<text x=\""
        <> showFFloat (Just 2) x ""
        <> "\" y=\""
        <> showFFloat (Just 2) y ""
        <> "\" font-size=\"12\" text-anchor=\"middle\" fill=\"#333\">"
        <> str
        <> "</text>\n"
    titleText :: Double -> Double -> String -> String
    titleText x y str =
      "<text x=\""
        <> show x
        <> "\" y=\""
        <> show y
        <> "\" font-size=\"18\" text-anchor=\"middle\" fill=\"#222\">"
        <> str
        <> "</text>\n"
    axisLabel :: Double -> Double -> String -> String
    axisLabel x y str =
      "<text x=\""
        <> show x
        <> "\" y=\""
        <> show y
        <> "\" font-size=\"14\" text-anchor=\"middle\" fill=\"#333\">"
        <> str
        <> "</text>\n"
    axisLabelRotated :: Double -> Double -> String -> String
    axisLabelRotated x y str =
      "<text x=\""
        <> show x
        <> "\" y=\""
        <> show y
        <> "\" font-size=\"14\" text-anchor=\"middle\" fill=\"#333\" transform=\"rotate(-90 "
        <> show x
        <> ","
        <> show y
        <> ")\">"
        <> str
        <> "</text>\n"
    gridColor = "#ddd" :: String
    renderSeries :: (Double -> Double) -> (Double -> Double) -> Series -> String
    renderSeries scaleX scaleY s =
      let pts = map (bimap scaleX scaleY) (seriesPoints s)
          pathD = "M " <> intercalate " L " [showFFloat (Just 2) x "" <> " " <> showFFloat (Just 2) y "" | (x, y) <- pts]
          linePath = "<path d=\"" <> pathD <> "\" fill=\"none\" stroke=\"" <> seriesColor s <> "\" stroke-width=\"2\"/>\n"
          dots = concatMap (\(x, y) -> "<circle cx=\"" <> showFFloat (Just 2) x "" <> "\" cy=\"" <> showFFloat (Just 2) y "" <> "\" r=\"3\" fill=\"" <> seriesColor s <> "\"/>\n") pts
       in linePath <> dots
    legendItem :: Double -> Double -> Series -> String
    legendItem x y s =
      "<line x1=\""
        <> show x
        <> "\" y1=\""
        <> show y
        <> "\" x2=\""
        <> show (x + 20.0)
        <> "\" y2=\""
        <> show y
        <> "\" stroke=\""
        <> seriesColor s
        <> "\" stroke-width=\"2\"/>\n"
        <> "<text x=\""
        <> show (x + 28.0)
        <> "\" y=\""
        <> show (y + 4.0)
        <> "\" font-size=\"12\" fill=\"#333\">"
        <> seriesName s
        <> "</text>\n"

-- | Format a log10 value as a human-readable number.
fmtLogValue :: Double -> String
fmtLogValue v =
  let rounded :: Int
      rounded = round (10 ** v)
      k :: Int
      k = 1000
   in if rounded >= k then show (rounded `div` k) <> "k" else show rounded

-- | Format a linear numeric value.
fmtLinearValue :: Double -> String
fmtLinearValue v =
  let rounded :: Int
      rounded = round v
      k :: Int
      k = 1000
   in if rounded >= k then show (rounded `div` k) <> "k" else show rounded

writeCsv :: FilePath -> [(Int, Double, Double, Double, Double)] -> IO ()
writeCsv path rows = do
  let header = "n,pure_ns_per_iter,pure_bytes_per_iter,io_ns_per_iter,io_bytes_per_iter"
      line (n, pps, ppa, ips, ipa) =
        intercalate "," [show n, showGFloat (Just 3) pps "", showGFloat (Just 3) ppa "", showGFloat (Just 3) ips "", showGFloat (Just 3) ipa ""]
  writeFile path (unlines (header : map line rows))

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "delim-chart: measuring trade-off across iteration counts"
  results <-
    mapM
      ( \n -> do
          (tp, bp) <- benchPure n
          (ti, bi) <- benchIO n
          let pps = fromIntegral tp / fromIntegral (n * 100)
              ppa = fromIntegral bp / fromIntegral (n * 100)
              ips = fromIntegral ti / fromIntegral (n * 100)
              ipa = fromIntegral bi / fromIntegral (n * 100)
          putStrLn $ show n <> " steps: pure " <> showGFloat (Just 2) pps " ns/iter / " <> showGFloat (Just 2) ppa " B/iter, IO " <> showGFloat (Just 2) ips " ns/iter / " <> showGFloat (Just 2) ipa " B/iter"
          pure (n, pps, ppa, ips, ipa)
      )
      sizes

  writeCsv "other/delim-data.csv" results

  let log10 :: Double -> Double
      log10 = logBase 10
      pureTime = [(log10 (fromIntegral n), log10 pps) | (n, pps, _, _, _) <- results]
      ioTime = [(log10 (fromIntegral n), log10 ips) | (n, _, _, ips, _) <- results]
      pureAlloc = [(log10 (fromIntegral n), ppa) | (n, _, ppa, _, _) <- results]
      ioAlloc = [(log10 (fromIntegral n), ipa) | (n, _, _, _, ipa) <- results]

  writeFile "other/delim-time.svg" $
    svgChart
      "Delim bench: time per iteration"
      "iterations"
      "ns / iter"
      fmtLogValue
      fmtLogValue
      [ Series "Traced Either (->)" "#2980b9" pureTime,
        Series "Traced Either (Kleisli IO)" "#d35400" ioTime
      ]
      (map fst pureTime <> map fst ioTime)
      (map snd pureTime <> map snd ioTime)

  writeFile "other/delim-alloc.svg" $
    svgChart
      "Delim bench: allocation per iteration"
      "iterations"
      "bytes / iter"
      fmtLogValue
      fmtLinearValue
      [ Series "Traced Either (->)" "#2980b9" pureAlloc,
        Series "Traced Either (Kleisli IO)" "#d35400" ioAlloc
      ]
      (map fst pureAlloc <> map fst ioAlloc)
      (map snd pureAlloc <> map snd ioAlloc)

  putStrLn "\noutputs: other/delim-data.csv, other/delim-time.svg, other/delim-alloc.svg"
