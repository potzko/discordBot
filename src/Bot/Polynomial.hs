-- Polynomials in x as typed in a chat message.
-- `parsePolynomial` reads the text into a sparse map from power to coefficient,
-- cheap enough to run on every message, and `coefficients` expands it into the
-- dense list, highest power first, that the solvers consume. `report` renders
-- the reply from those coefficients and their roots.
{-# LANGUAGE OverloadedStrings #-}
module Bot.Polynomial
  (Polynomial, parsePolynomial, parseSeries, coefficients, report) where

import Data.Char (isDigit, isSpace)
import Data.Complex (Complex((:+)))
import Data.Functor (($>))
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Numeric (showFFloat)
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

-- The `series` command, whose prefix is required.
parseSeries :: T.Text -> Maybe Polynomial
parseSeries message =
  parsePolynomial =<< T.stripPrefix "series" (T.toLower (T.stripStart message))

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

-- Both lists the reply needs: coefficients highest power first, then the roots.
report :: [Double] -> [Complex Double] -> T.Text
report coeffs roots = T.intercalate "\n" $
  ["Polynomial: " <> showPolynomial coeffs, "", "Roots:"]
    ++ map (("r = " <>) . showRoot) roots
    ++ ["", "Factorized form:", lead <> T.concat (map showFactor roots)]
  where
    lead = case take 1 coeffs of
      [1] -> ""
      [-1] -> "-"
      cs -> T.concat (map showCoefficient cs)

showPolynomial :: [Double] -> T.Text
showPolynomial coeffs = T.concat (zipWith signed [0 :: Int ..] terms)
  where
    terms = [(c, k) | (c, k) <- zip coeffs powers, c /= 0]
    powers = [length coeffs - 1, length coeffs - 2 ..]
    signed i (c, k) = sign' i (c < 0) <> magnitude' (abs c) k <> power' k
    sign' 0 negative = if negative then "-" else ""
    sign' _ negative = if negative then " - " else " + "
    magnitude' c k = if c == 1 && k > 0 then "" else showCoefficient c
    power' 0 = ""
    power' 1 = "x"
    power' k = "x^" <> T.pack (show k)

-- Exact, so that a tiny coefficient is never displayed as zero.
showCoefficient :: Double -> T.Text
showCoefficient c
  | c == fromInteger whole = T.pack (show whole)
  | otherwise = T.pack (show c)
  where whole = round c

showRoot :: Complex Double -> T.Text
showRoot (re :+ im)
  | abs im < 1e-8 = showPart re
  | otherwise = showPart re <> (if im < 0 then " - " else " + ")
      <> showPart (abs im) <> "j"

showPart :: Double -> T.Text
showPart v
  | abs (v - fromInteger whole) < 1e-8 = T.pack (show whole)
  | fixed == "-0.0000" = "0.0000"
  | otherwise = T.pack fixed
  where
    whole = round v
    fixed = showFFloat (Just 4) v ""

showFactor :: Complex Double -> T.Text
showFactor z@(re :+ im)
  | abs im >= 1e-8 = "(x - (" <> showRoot z <> "))"
  | abs re < 1e-8 = "x"
  | re < 0 = "(x + " <> showPart (abs re) <> ")"
  | otherwise = "(x - " <> showPart re <> ")"
