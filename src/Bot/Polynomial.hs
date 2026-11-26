-- Polynomials in x as typed in a chat message.
-- `parsePolynomial` reads the text into a sparse map from power to coefficient,
-- cheap enough to run on every message, and `coefficients` expands it into the
-- dense list, highest power first, that the solvers consume.
{-# LANGUAGE OverloadedStrings #-}
module Bot.Polynomial (Polynomial, parsePolynomial, coefficients) where

import Data.Char (isDigit, isSpace)
import Data.Functor (($>))
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Text.ParserCombinators.ReadP

type Polynomial = Map.Map Integer Double

-- Nothing unless the whole message is a polynomial that actually depends on x.
parsePolynomial :: T.Text -> Maybe Polynomial
parsePolynomial message =
  let squashed = T.filter (not . isSpace) (T.toLower message)
      body = fromMaybe squashed (T.stripPrefix "solve" squashed)
  in case readP_to_S polynomial (T.unpack body) of
       [(terms, "")] -> solvable (Map.filter (/= 0) (Map.fromListWith (+) terms))
       _ -> Nothing
  where
    solvable p
      | any isInfinite p || all ((== 0) . fst) (Map.toList p) = Nothing
      | otherwise = Just p

-- A huge power makes a huge list, so only call this under the action limits.
coefficients :: Polynomial -> [Double]
coefficients p = [Map.findWithDefault 0 k p | k <- [degree, degree - 1 .. 0]]
  where degree = maybe 0 fst (Map.lookupMax p)

polynomial :: ReadP [(Integer, Double)]
polynomial = do
  leading <- term =<< (sign <++ pure 1)
  rest <- many (term =<< sign)
  eof
  return (leading : rest)

sign :: ReadP Double
sign = (char '+' $> 1) +++ (char '-' $> (-1))

term :: Double -> ReadP (Integer, Double)
term s = scaled <++ bare
  where
    scaled = do
      c <- number
      k <- power <++ pure 0
      return (k, s * c)
    bare = fmap (\k -> (k, s)) power

power :: ReadP Integer
power = char 'x' *> ((char '^' *> fmap read digits) <++ pure 1)

number :: ReadP Double
number = do
  whole <- digits
  fraction <- ((:) <$> char '.' <*> digits) <++ pure ""
  scale <- scientific <++ pure ""
  return (read (whole ++ fraction ++ scale))
  where
    scientific = do
      e <- char 'e'
      s <- string "-" <++ string "+" <++ pure ""
      ds <- digits
      return (e : s ++ ds)

digits :: ReadP String
digits = munch1 isDigit
