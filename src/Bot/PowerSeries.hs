-- Polynomial roots from the hyper-Catalan series of Wildberger and Rubine,
-- "A Hyper-Catalan Series Solution to Polynomial Equations, and the Geode".
-- `fourFaces` evaluates the series truncated at four faces, and `seriesRoots`
-- repeats it from successive guesses, deflating the roots as it finds them.
{-# LANGUAGE BangPatterns, MonoLocalBinds #-}
-- Polynomial passes are the whole cost, so their accumulators stay unboxed.
{-# OPTIONS_GHC -O2 -fmax-worker-args=32 #-}
module Bot.PowerSeries (fourFaces, seriesRoots) where

import Data.Array.Base (unsafeAt)
import Data.Array.ST (STUArray, newArray_, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, listArray)
import Data.Complex (Complex((:+)), cis, conjugate, imagPart, magnitude)
import Control.Monad.ST (ST)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe)

maxSteps :: Int
maxSteps = 200

-- S solves S = 1 + t2 S^2 + t3 S^3 + ... With S = 1 + x and phi(x) the right
-- side without its 1, weighting every t by f gives x = f phi(x), and Lagrange
-- inversion makes the sum of all hyper-Catalan terms with m faces equal to the
-- coefficient of x^(m-1) in phi^m, divided by m. Four faces read only the
-- coefficients a0 to a3 of phi, a_j = sum of t_k binomial(k, j).
--
-- t6 onwards is left out. A step has t_k of order h^(k-1) in its size h, so
-- those terms are no larger than the faces already dropped, and the order of
-- convergence stays five.
fourFaces
  :: Complex Double -> Complex Double -> Complex Double -> Complex Double
  -> Complex Double
fourFaces t2 t3 t4 t5 =
  1 + a0 * (1 + a1 + a0 * (a2 + a0 * a3 + 3 * a1 * a2) + a1 * a1 * (1 + a1))
  where
    a0 = t2 + t3 + t4 + t5
    a1 = 2 * t2 + 3 * t3 + 4 * t4 + 5 * t5
    a2 = t2 + 3 * t3 + 6 * t4 + 10 * t5
    a3 = t3 + 4 * t4 + 10 * t5

-- A polynomial's degree and, highest power first, three doubles for each
-- coefficient: its real part, imaginary part and magnitude.
data Poly = Poly !Int !(UArray Int Double)

fromCoefficients :: [Complex Double] -> Poly
fromCoefficients cs = Poly degree (listArray (0, 3 * degree + 2) flat)
  where
    degree = length cs - 1
    flat = concatMap (\c@(re :+ im) -> [re, im, magnitude c]) cs

coefficient :: Poly -> Int -> Complex Double
coefficient (Poly _ a) i = unsafeAt a (3 * i) :+ unsafeAt a (3 * i + 1)

size :: Poly -> Int -> Double
size (Poly _ a) i = unsafeAt a (3 * i + 2)

-- An accumulator for the passes. `Data.Complex` is polymorphic, so its parts
-- stay boxed in a loop and every coefficient would allocate.
data C = C !Double !Double

-- acc z + next
horner :: C -> C -> C -> C
horner (C x y) (C a b) (C c d) = C (a * x - b * y + c) (a * y + b * x + d)

parts :: Complex Double -> C
parts (re :+ im) = C re im

whole :: C -> Complex Double
whole (C re im) = re :+ im

at :: Poly -> Int -> C
at p = parts . coefficient p

-- A guess z, the height |p(z)| and the sum of the term sizes of p(z).
data Point = Point !(Complex Double) !Double !Double

evaluate :: Poly -> Complex Double -> Point
evaluate p@(Poly degree _) z = go 0 (C 0 0) 0
  where
    x = parts z
    r = magnitude z
    go !i !acc !total
      | i > degree = Point z (magnitude (whole acc)) total
      | otherwise =
          go (i + 1) (horner x acc (at p i)) (total * r + size p i)

-- The first six coefficients c0 to c5 of p(z + h) as a polynomial in h.
data Jet = Jet
  !(Complex Double) !(Complex Double) !(Complex Double)
  !(Complex Double) !(Complex Double) !(Complex Double)

-- One pass of repeated synthetic division, all six quotients at once.
jet :: Poly -> Complex Double -> Jet
jet p@(Poly degree _) z = go 0 zero zero zero zero zero zero
  where
    zero = C 0 0
    x = parts z
    go !i !c0 !c1 !c2 !c3 !c4 !c5
      | i > degree =
          Jet (whole c0) (whole c1) (whole c2) (whole c3) (whole c4) (whole c5)
      | otherwise =
          go (i + 1) (horner x c0 (at p i)) (horner x c1 c0) (horner x c2 c1)
            (horner x c3 c2) (horner x c4 c3) (horner x c5 c4)

-- With p(z + h) = c0 - b h + c2 h^2 + ... the paper gives the zero
-- h = (c0 / b) S, where t_k = c_k (c0 / b)^(k-1) / b. The series only
-- converges for small t, so a step aims at p(z + h) = (1 - l) p(z) instead,
-- which replaces c0 by l c0, and halves l until |p| really drops, giving up
-- after 60 tries.
step :: Poly -> Point -> Maybe Point
step p (Point z height total)
  -- Nothing is left to gain below rounding error.
  | height <= 4.0e-16 * total = Nothing
  -- The series needs b /= 0, so step off a stationary point.
  | c1 == 0 =
      Just (evaluate p (z + (1.0e-3 * (1 + magnitude z) :+ 0) * cis 1))
  | otherwise =
      find improves (map (evaluate p . aim) (take 60 (iterate (/ 2) 1)))
  where
    Jet c0 c1 c2 c3 c4 c5 = jet p z
    b = negate c1
    aim l =
      let u = l * c0 / b
          v = u / b
          w = v * u
          x = w * u
      in z + u * fourFaces (c2 * v) (c3 * w) (c4 * x) (c5 * x * u)
    improves (Point _ next _) = next < height

root :: Poly -> Complex Double -> Point
root p = go maxSteps . evaluate p
  where
    go 0 point = point
    go left point = maybe point (go (left - 1 :: Int)) (step p point)

-- Whether |p(z)| is small beside the sum of its term sizes.
settled :: Point -> Bool
settled (Point _ height total) = height <= 1.0e-8 * total

-- Guesses off the real axis, first at the geometric mean of the root sizes and
-- then at the scale of the largest (Fujiwara's bound). The inner circle keeps
-- powers of the guess finite at high degree and takes small roots first, which
-- is the stable order to deflate in. A drop in |p| can be too small for a double
-- to show, so a stalled search starts over from another angle.
search :: Poly -> Complex Double
search p@(Poly degree _) = z
  where
    Point z _ _ = fromMaybe (root p 0) (find settled attempts)
    attempts =
      [ root p ((radius :+ 0) * cis angle)
      | radius <- [mean, bound], angle <- [1 .. 8] ]
    mean = estimate degree
    bound = maximum (map estimate [1 .. degree])
    estimate k = (size p k / size p 0) ** (1 / fromIntegral k)

-- Divides out the factor (x - r).
deflate :: Complex Double -> Poly -> Poly
deflate r p@(Poly degree _) = Poly (degree - 1) (runSTUArray quotient)
  where
    x = parts r
    quotient :: ST s (STUArray s Int Double)
    quotient = do
      out <- newArray_ (0, 3 * degree - 1)
      let go !i !acc
            | i >= degree = return out
            | otherwise = do
                let next@(C re im) = horner x acc (at p i)
                writeArray out (3 * i) re
                writeArray out (3 * i + 1) im
                writeArray out (3 * i + 2) (magnitude (re :+ im))
                go (i + 1) next
      go 0 (C 0 0)

-- Takes real coefficients highest power first, with a nonzero leading one. Each
-- root is found on the deflated polynomial, then refined on the original to shed
-- the error that deflation accumulates. A root clearly off the real axis brings
-- its conjugate along without a second search. The margin is wide because a
-- repeated real root is only found to a few digits, and so lands off the axis.
seriesRoots :: [Double] -> [Complex Double]
seriesRoots coeffs = peel original
  where
    original = fromCoefficients (map (:+ 0) coeffs)
    peel p@(Poly degree _)
      | degree < 1 = []
      | otherwise =
          let Point r _ _ = root original (search p)
              paired = degree > 1 && abs (imagPart r) > 1.0e-2 * magnitude r
              found = if paired then [r, conjugate r] else [r]
          in found ++ peel (foldl' (flip deflate) p found)
