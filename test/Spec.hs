-- Plain assertion tests for the polynomial parser, report and series solver.
-- `check` names each case and `main` fails if any case is false.
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Data.Complex (Complex((:+)), cis, magnitude)
import Data.List (delete, foldl', minimumBy)
import Data.Ord (comparing)
import qualified Data.Text as T
import System.Exit (exitFailure)
import System.Mem (setAllocationCounter, enableAllocationLimit, disableAllocationLimit)
import Bot.Polynomial (parsePolynomial, parseSeries, coefficients, report)
import Bot.PowerSeries (fourFaces, seriesRoots)

check :: String -> Bool -> IO Bool
check name ok = do
  unless ok $ putStrLn ("FAIL: " ++ name)
  return ok

parsed :: T.Text -> Maybe [Double]
parsed = fmap coefficients . parsePolynomial

parses :: (T.Text, [Double]) -> IO Bool
parses (input, expected) = check (T.unpack input) (parsed input == Just expected)

ignores :: T.Text -> IO Bool
ignores input = check ("ignores " ++ show input) (parsePolynomial input == Nothing)

reports :: (String, [Double], [Complex Double], T.Text, T.Text) -> IO Bool
reports (name, coeffs, roots, shown, factored) =
  let ls = T.lines (report coeffs roots)
  in check name (take 1 ls == ["Polynomial: " <> shown] && last ls == factored)

near :: Double -> Complex Double -> Complex Double -> Bool
near tolerance a b = magnitude (a - b) <= tolerance * max 1 (magnitude b)

-- Pairs every expected root with a distinct found one.
matches :: Double -> [Complex Double] -> [Complex Double] -> Bool
matches _ [] found = null found
matches _ _ [] = False
matches tolerance (r : rest) found =
  let closest = minimumBy (comparing (magnitude . subtract r)) found
  in near tolerance closest r && matches tolerance rest (delete closest found)

solves :: (String, Double, [Double], [Complex Double]) -> IO Bool
solves (name, tolerance, coeffs, expected) =
  check ("series " ++ name) (matches tolerance expected (seriesRoots coeffs))

-- Solves under the allocation budget the bot gives an action, which throws
-- when exceeded, and checks each residual against the sizes of its terms.
affordable :: Int -> IO Bool
affordable n = do
  setAllocationCounter (100 * 1024 * 1024)
  enableAllocationLimit
  let coeffs = 1 : take n (map spread (iterate scramble n))
      scramble x = (x * 1103515245 + 12345) `mod` 2147483648
      spread x = fromIntegral (x `mod` 2001 - 1000) / 100
      -- Outside the unit circle the reversed polynomial is read at 1/z, since
      -- the powers of z overflow a double.
      fits z
        | magnitude z <= 1 = small z coeffs
        | otherwise = small (1 / z) (reverse coeffs)
      small z cs =
        magnitude (foldl' (\acc c -> acc * z + (c :+ 0)) 0 cs)
          <= 1.0e-9 * foldl' (\acc c -> acc * magnitude z + abs c) 0 cs
      found = seriesRoots coeffs
  ok <- check ("series affords degree " ++ show n)
    (length found == n && all fits found)
  disableAllocationLimit
  return ok

-- Whether the roots multiply back out to the monic polynomial they came from.
rebuilds :: [Double] -> IO Bool
rebuilds coeffs = check ("series rebuilds " ++ show coeffs)
  (and (zipWith (\c b -> magnitude ((c :+ 0) - b) <= 1.0e-8) coeffs built))
  where
    built = foldl' factor [1] (seriesRoots coeffs)
    factor p r = zipWith (-) (p ++ [0]) (0 : map (r *) p)

unity :: Int -> [Complex Double]
unity n = [cis (2 * pi * fromIntegral k / fromIntegral n) | k <- [0 .. n - 1]]

main :: IO ()
main = do
  results <- sequence $
    map parses
      [ ("x^2 - 1", [1, 0, -1])
      , ("solve x^2 - 1", [1, 0, -1])
      , ("SOLVE\n-X^2 + 4", [-1, 0, 4])
      , ("0x^2 + x - 1", [1, -1])
      , ("x + x^2 - x^2", [1, 0])
      , ("2.5x - 1e-10", [2.5, -1.0e-10])
      , ("5 + x", [1, 5])
      ]
    ++ map ignores
      [ "", "+", "solve", "5", "x - x", "xd", "xylophone", "x^", "x^-1", "2^x"
      , "x^1.5", "x +", "x -- 1", "Infinity x", "1e999x", "solve solve x", "series x" ]
  shown <- mapM reports
    [ ("leading factor", [2, 0, -8], [2, -2], "2x^2 - 8", "2(x - 2)(x + 2)")
    , ("negative lead", [-1, 0, 4], [2, -2], "-x^2 + 4", "-(x - 2)(x + 2)")
    , ("zero root", [1, 0], [0], "x", "x")
    , ("complex", [1, 0, 1], [0 :+ (-1), 0 :+ 1], "x^2 + 1",
        "(x - (0 - 1j))(x - (0 + 1j))")
    , ("fractions", [0.5, -1.0e-10], [2.0e-10], "0.5x - 1.0e-10", "0.5x")
    ]
  listed <- check "root lines"
    ("r = -0.5000 - 0.8660j" `elem` T.lines (report [1, 1, 1] [(-0.5) :+ (-0.866)]))
  command <- check "series command needs its prefix"
    (fmap coefficients (parseSeries "Series x^2 - 1") == Just [1, 0, -1]
      && parseSeries "x^2 - 1" == Nothing && parseSeries "series" == Nothing)
  catalan <- check "four faces of the Catalan series"
    (near 1.0e-12 (fourFaces 0.1 0 0 0) 1.1264)
  -- The cubic of section 8 in Wildberger and Rubine, four faces deep.
  wallis <- check "four faces of Wallis's cubic"
    (near 1.0e-9 (0.1 * fourFaces (-0.06) (-0.001) 0 0) 0.09455459499550001)
  solved <- mapM solves
    [ ("linear", 1.0e-12, [2, -8], [4])
    , ("real pair", 1.0e-12, [1, 0, -1], [1, -1])
    , ("imaginary pair", 1.0e-12, [1, 0, 1], [0 :+ 1, 0 :+ (-1)])
    , ("Wallis", 1.0e-12, [1, 0, -2, -5],
        [ 2.0945514815423265
        , (-1.0472757407711633) :+ 1.1359398890889282
        , (-1.0472757407711633) :+ (-1.1359398890889282) ])
    , ("zero roots", 1.0e-4, [1, 0, 0, 0], [0, 0, 0])
    , ("double root", 1.0e-6, [1, -2, 1], [1, 1])
    , ("quintuple root", 1.0e-2, [1, -5, 10, -10, 5, -1], replicate 5 1)
    , ("large roots", 1.0e-12, [1, 0, -1.0e12], [1.0e6, -1.0e6])
    , ("huge roots", 1.0e-12, [1, 0, -1.0e40], [1.0e20, -1.0e20])
    , ("tiny pair", 1.0e-15, [1, 0, -1.0e-20], [1.0e-10, -1.0e-10])
    , ("sixth roots of a million", 1.0e-9, [1, 0, 0, 0, 0, 0, -1.0e6],
        map (10 *) (unity 6))
    -- Flat around the origin, where a stray step stalls.
    , ("fifty fifth roots of a million", 1.0e-9, 1 : replicate 54 0 ++ [-1.0e6],
        map ((1.0e6 ** (1 / 55) :+ 0) *) (unity 55))
    , ("small roots", 1.0e-6, [1, -3.0e-6, 2.0e-12], [1.0e-6, 2.0e-6])
    , ("spread roots", 1.0e-9, [1, -1001, 1000], [1, 1000])
    , ("degree twenty", 1.0e-9, 1 : replicate 19 0 ++ [-1], unity 20)
    , ("one to eight", 1.0e-6,
        [1, -36, 546, -4536, 22449, -67284, 118124, -109584, 40320],
        map fromIntegral [1 .. 8 :: Int])
    ]
  large <- mapM affordable [100, 300, 1000]
  repeated <- mapM rebuilds [[1, -11, 45, -81, 54], [1, 9, 27, 27]]
  unless (and (command : catalan : wallis : listed : large ++ repeated ++ solved ++ shown ++ results)) exitFailure
