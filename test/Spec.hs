-- Plain assertion tests for the polynomial parser and report.
-- `check` names each case and `main` fails if any case is false.
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import qualified Data.Text as T
import System.Exit (exitFailure)
import Bot.Polynomial (parsePolynomial, coefficients)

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
  unless (and results) exitFailure
