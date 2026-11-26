-- Polynomial roots from the hyper-Catalan series of Wildberger and Rubine,
-- "A Hyper-Catalan Series Solution to Polynomial Equations, and the Geode".
-- `hyperCatalanSum` evaluates the series truncated by number of faces, and
-- `seriesRoots` repeats it from successive guesses, deflating root by root.
module Bot.PowerSeries (hyperCatalanSum, seriesRoots) where

import Data.Complex (Complex((:+)), cis, magnitude)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe)

-- Faces kept in each series step. Each step then converges at order faces + 1.
faces :: Int
faces = 4

maxSteps :: Int
maxSteps = 200

-- S solves S = 1 + t2 S^2 + t3 S^3 + ... With S = 1 + x and phi(x) the right
-- side without its 1, weighting every t by f gives x = f phi(x), and Lagrange
-- inversion makes the sum of all hyper-Catalan terms with m faces equal to the
-- coefficient of x^(m-1) in phi^m, divided by m. Only the first n coefficients
-- of phi are ever read, a_j = sum of t_k binomial(k, j), so one pass over the
-- argument [t2, t3, ...] leaves arithmetic whose cost ignores the degree.
hyperCatalanSum :: Int -> [Complex Double] -> Complex Double
hyperCatalanSum n ts = 1 + sum (zipWith layer [1 .. n] (iterate (mul phi) phi))
  where
    phi = foldl' add (replicate n 0) (zip [2 :: Int ..] ts)
    add acc (k, t) =
      let next = zipWith (\a b -> a + (b :+ 0) * t) acc (binomials k)
      in sum next `seq` next
    binomials k = scanl (\b j -> b * fromIntegral (k - j) / fromIntegral (j + 1))
                    1 [0 ..]
    layer m power = power !! (m - 1) / fromIntegral m
    mul a b = [sum (zipWith (*) a (reverse (take k b))) | k <- [1 .. n]]

-- Coefficients lowest power first from here on.
evaluate :: [Complex Double] -> Complex Double -> Complex Double
evaluate cs z = foldr (\c acc -> c + z * acc) 0 cs

-- The coefficients of p(z + h) as a polynomial in h.
shift :: Complex Double -> [Complex Double] -> [Complex Double]
shift _ [] = []
shift z cs = case scanr1 (\c acc -> c + z * acc) cs of
  value : quotient -> value : shift z quotient
  [] -> []

-- Whether |p(z)| is at most this fraction of the sum of its term sizes.
within :: Double -> [Complex Double] -> Complex Double -> Bool
within fraction cs z = magnitude (evaluate cs z) <= fraction * size
  where size = foldr (\c acc -> magnitude c + magnitude z * acc) 0 cs

-- With p(z + h) = c0 - c1 h + c2 h^2 + ... the paper gives the zero
-- h = (c0 / c1) S, where t_k = c_k (c0 / c1)^(k-1) / c1. The series only
-- converges for small t, so a step aims at p(z + h) = (1 - l) p(z) instead,
-- which replaces c0 by l c0, and halves l until |p| really drops or the move
-- vanishes. The count caps the halving when overflow turns every move into NaN.
step :: [Complex Double] -> Complex Double -> Maybe (Complex Double)
step cs z
  -- Nothing is left to gain below rounding error.
  | within 4.0e-16 cs z = Nothing
  | otherwise = case shift z cs of
    c0 : negC1 : higher
      | c0 == 0 -> Nothing
      -- The series needs c1 /= 0, so step off a stationary point.
      | negC1 == 0 -> Just (z + (1.0e-3 * (1 + magnitude z) :+ 0) * cis 1)
      | otherwise ->
          let c1 = negate negC1
              aim l =
                let u = l * c0 / c1
                    ts = zipWith (\c power -> c / c1 * power) higher (iterate (* u) u)
                in z + u * hyperCatalanSum faces ts
              improves next = magnitude (evaluate cs next) < magnitude c0
          in find improves (map aim (take 60 (iterate (/ 2) 1)))
    _ -> Nothing

root :: [Complex Double] -> Complex Double -> Complex Double
root cs = go maxSteps
  where
    go 0 z = z
    go left z = maybe z (go (left - 1 :: Int)) (step cs z)

-- Guesses on the scale of the largest roots (Fujiwara's bound), off the real
-- axis. Starting far below that scale, or stepping into a flat region, can leave
-- a drop in |p| too small for a double to show, so a stalled search starts over
-- from another angle.
search :: [Complex Double] -> Complex Double
search cs = fromMaybe (root cs 0) (find (within 1.0e-8 cs) attempts)
  where
    attempts = [root cs ((bound :+ 0) * cis angle) | angle <- [1 .. 8]]
    bound = case reverse cs of
      leading : rest -> maximum (0 : zipWith (radius leading) [1 ..] rest)
      [] -> 0
    radius leading k c = magnitude (c / leading) ** (1 / fromIntegral (k :: Int))

-- Divides out the factor (x - r).
deflate :: Complex Double -> [Complex Double] -> [Complex Double]
deflate r cs = drop 1 (scanr1 (\c acc -> c + r * acc) cs)

-- Takes coefficients highest power first, with a nonzero leading one. Each root
-- is found on the deflated polynomial, then refined on the original to shed the
-- error that deflation accumulates.
seriesRoots :: [Double] -> [Complex Double]
seriesRoots coeffs = peel original
  where
    original = foldl' (\acc c -> (c :+ 0) : acc) [] coeffs
    peel cs
      | length cs < 2 = []
      | otherwise =
          let r = root original (search cs)
          in r : peel (deflate r cs)
