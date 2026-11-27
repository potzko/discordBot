-- The polynomial commands. `polinoeAction` answers a bare polynomial, `solve`
-- or `series` with the power series solver, `aberthAction` answers `arbeth` with
-- Aberth iteration. Parsing and the reply text live in Bot.Polynomial.
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}
module Bot.PolinomeAction (polinoeAction, aberthAction) where

import Discord.Types
import Control.Monad (unless)
import Data.Complex (Complex((:+)), cis)
import Data.Maybe (isJust)
import qualified Data.Text as T
import Bot.Types
import Bot.Util (sendMessageSafe)
import Bot.Polynomial
  (Polynomial, parsePolynomial, parseAberth, coefficients, report)
import Bot.PowerSeries (seriesRoots)

-- Polynomial evaluation
evalPoly :: [Double] -> Complex Double -> Complex Double
evalPoly coeffs z = sum $ zipWith (\c i -> (c :+ 0) * z^^i) (reverse coeffs) [0..]

evalPolyDeriv :: [Double] -> Complex Double -> Complex Double
evalPolyDeriv coeffs z =
  let deg = length coeffs - 1
      derivCoeffs = zipWith (*) (map fromIntegral [deg, deg-1 .. 1]) (init coeffs)
  in evalPoly derivCoeffs z

-- Initial guesses based on uniform angle and radius
initialGuesses :: Int -> [Complex Double]
initialGuesses deg =
  let radius = 1.5
      angles = [2 * pi * fromIntegral k / fromIntegral deg | k <- [0..deg-1]]
  in [radius * cis theta | theta <- angles]

-- Aberth iteration
iterateAberth :: [Double] -> [Complex Double] -> Int -> [Complex Double]
iterateAberth _ guesses 0 = guesses
iterateAberth coeffs guesses n =
  let update j zj =
        let fz = evalPoly coeffs zj
            f'z = evalPolyDeriv coeffs zj
            sumTerms = sum [1 / (zj - zk) | (k, zk) <- zip [0..] guesses, k /= j]
        in zj - fz / f'z / (1 - (fz / f'z) * sumTerms)
      newGuesses = zipWith update [0..] guesses
  in iterateAberth coeffs newGuesses (n - 1)

aberthSolve :: [Double] -> [Complex Double]
aberthSolve coeffs =
  iterateAberth coeffs (initialGuesses (length coeffs - 1)) 50

-- Matching only parses, the expansion to a dense list happens in the run step
-- where the time and memory limits apply.
solverAction
  :: String
  -> (T.Text -> Maybe Polynomial)
  -> ([Double] -> [Complex Double])
  -> BotAction GlobalState
solverAction name parse solve = BotAction
  { botActionName = name
  , matchMsg = onText (\_ msg -> isJust (parse msg))
  , runAction = \event _ -> case event of
      MessageCreate msg -> unless (userIsBot (messageAuthor msg)) $
        case coefficients <$> parse (messageContent msg) of
          Nothing -> return ()
          Just coeffs -> sendMessageSafe name (messageChannelId msg)
                           (report coeffs (solve coeffs))
      _ -> return ()
  , actionMemBudget = Nothing
  }

polinoeAction :: BotAction GlobalState
polinoeAction = solverAction "PolinomeAction" parsePolynomial seriesRoots

aberthAction :: BotAction GlobalState
aberthAction = solverAction "AberthAction" parseAberth aberthSolve
