-- Plain assertion tests for the polynomial parser and report.
-- `check` names each case and `main` fails if any case is false.
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Data.Complex (Complex((:+)))
import qualified Data.Text as T
import System.Exit (exitFailure)
import Bot.Polynomial (parsePolynomial, coefficients, report)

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
      , "x^1.5", "x +", "x -- 1", "Infinity x", "1e999x", "solve solve x" ]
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
  unless (and (listed : shown ++ results)) exitFailure
