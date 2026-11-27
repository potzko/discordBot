-- Plain assertion tests for the polynomial parser, report, series solver, rebase and help pages.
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
import Bot.Polynomial (parsePolynomial, parseAberth, coefficients, report)
import Bot.HelpAction (helpReply)
import Bot.PowerSeries (fourFaces, seriesRoots)
import Bot.RebaseAction (rebaseReply)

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

reports :: (String, [Double], [Complex Double], T.Text) -> IO Bool
reports (name, coeffs, roots, expected) =
  check name (report coeffs roots == expected)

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

badBase, usage :: T.Text
badBase = "A base is a whole number or a fraction a/b with |a| > |b|, |a| at most \
  \64, or 1."
usage = "Usage: `rebase <number> <fromBase> <toBase>`"

rebases :: (T.Text, T.Text) -> IO Bool
rebases (input, expected) = check ("rebase " ++ T.unpack input)
  (rebaseReply ("rebase " <> input) == expected)

-- The default reply lists every page, each page exists, and every reply fits in
-- one Discord message, which holds 2000 characters.
helps :: IO Bool
helps = check "help pages" (listed && all fits replies && ignored && fallback)
  where
    reply = helpReply . T.pack
    number n = reply ("help -" ++ show (n :: Int))
    index = reply "help"
    pages = takeWhile (/= index) (map number [0 ..])
    replies = index : pages
    fits = maybe False ((<= 2000) . T.length)
    listed = length pages > 1 && and
      [ maybe False (T.isInfixOf (T.pack ("`help -" ++ show n ++ "`"))) index
      | n <- [0 .. length pages - 1] ]
    ignored = all ((== Nothing) . reply)
      ["", "help me", "helpful", "help -0 please", "say help"]
    fallback = all ((== index) . reply)
      ["Help", " help ", "help -99", "help -x", "help -- math"]
      && reply "HELP -1" == number 1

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
      , ("Series x^2 - 1", [1, 0, -1])
      ]
    ++ map ignores
      [ "", "+", "solve", "5", "x - x", "xd", "xylophone", "x^", "x^-1", "2^x"
      , "x^1.5", "x +", "x -- 1", "Infinity x", "1e999x", "solve solve x"
      , "solve series x", "aberth x" ]
  shown <- mapM reports
    [ ("real roots", [2, 0, -8], [2, -2],
        "roots to 2x^2 - 8\n\n```\n2\n-2\n```")
    , ("complex roots", [1, 0, 1], [0 :+ (-1), 0 :+ 1],
        "roots to x^2 + 1\n\n```\n0 - 1i\n0 + 1i\n```")
    , ("fractions", [1, 1, 1], [(-0.5) :+ (-0.866)],
        "roots to x^2 + x + 1\n\n```\n-0.5000 - 0.8660i\n```")
    , ("tiny coefficient", [0.5, -1.0e-10], [2.0e-10],
        "roots to 0.5x - 1.0e-10\n\n```\n0\n```")
    ]
  command <- check "aberth command needs its prefix"
    (fmap coefficients (parseAberth "Aberth x^2 - 1") == Just [1, 0, -1]
      && all ((== Nothing) . parseAberth)
           ["x^2 - 1", "aberth", "aberth solve x", "arbeth x", "solve x"])
  rebased <- mapM rebases
    [ ("12 10 2", "`12` (base 10) = `1100` (base 2)")
    , ("2 10 -2", "`2` (base 10) = `110` (base -2)")
    , ("110 -2 10", "`110` (base -2) = `2` (base 10)")
    , ("-3 10 -2", "`-3` (base 10) = `1101` (base -2)")
    , ("2 10 2/-1", "`2` (base 10) = `110` (base -2)")
    , ("3 10 3/2", "`3` (base 10) = `20` (base 3/2)")
    , ("3 10 -3/-2", "`3` (base 10) = `20` (base 3/2)")
    , ("20 6/4 10", "`20` (base 3/2) = `3` (base 10)")
    , ("1 10 -3/2", "`1` (base 10) = `1` (base -3/2)")
    , ("-1 10 -3/2", "`-1` (base 10) = `22` (base -3/2)")
    , ("-1 10 3/-2", "`-1` (base 10) = `22` (base -3/2)")
    , ("-5 10 2", "`-5` (base 10) = `-101` (base 2)")
    , ("-101 2 10", "`-101` (base 2) = `-5` (base 10)")
    , ("5 10 1", "`5` (base 10) = `11111` (base 1)")
    , ("11 3/2 10", "`11` (base 3/2) is 5/2, only whole numbers can be rewritten.")
    , ("2 2 10", "Invalid digits for source base.")
    , ("5 10 1/2", badBase), ("5 10 -1", badBase), ("5 10 0", badBase)
    , ("5 10 3/0", badBase), ("5 10 65", badBase), ("5 10 4/4/4", usage)
    , ("5 10 1.5", usage), ("5 10", usage)
    ]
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
  helped <- helps
  repeated <- mapM rebuilds [[1, -11, 45, -81, 54], [1, 9, 27, 27]]
  unless (and (helped : command : catalan : wallis : large ++ rebased ++ repeated ++ solved ++ shown ++ results)) exitFailure
