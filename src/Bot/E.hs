{-|
Module      : Bot.E
Description : Discord command printing a block of decimal digits of e starting
              at a user-supplied offset. Uses binary splitting on the Taylor
              series e = Σ 1/k! to keep the partial sum as a single exact
              rational (P, Q) all the way down, with one final integer
              divide producing the decimal expansion. Exploits GMP's
              subquadratic bignum multiplication via balanced divide-and-
              conquer, giving O(M(prec) · log prec) instead of the
              left-to-right loop's O(M · prec).
|-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
module Bot.E (eAction) where

import Discord.Types
import Control.Monad (void, unless)
import qualified Data.Text as T
import Text.Read (readMaybe)
import Bot.Util (sendMessageSafe)
import Bot.Types

-- | Number of decimal digits emitted per command invocation.
decBlock :: Int
decBlock = 100

-- | Internal extra precision. We compute at (prec + precPadding) digits and
--   trim the last precPadding off so that any rare integer-boundary wobble
--   from the series truncation lands outside the slice we keep. 10 is far
--   more than enough — boundary cases require runs of 9's/0's at exactly
--   the wrong positions, which for e have probability ~10^(-precPadding).
precPadding :: Int
precPadding = 10

-- | floor(e · 10^prec) via binary splitting on Σ 1/k!.
--   Single exact rational, single final integer divide. No truncation along
--   the way (unlike the left-to-right `term := term `div` k` loop).
scaledE :: Int -> Integer
scaledE prec =
  let !nTerms  = termsNeeded prec
      (!p, !q) = bsE 0 nTerms
  in (p * 10 ^ prec) `div` q

-- | Smallest n with n! > 10^prec — i.e., enough terms in the Taylor series
--   so that the tail Σ_{k≥n} 1/k! < 10^(-prec). Walks up adding log10 k to
--   a Double accumulator. Cheap (microseconds even for prec = 10^6).
termsNeeded :: Int -> Int
termsNeeded prec = go 1 0.0
  where
    !target = fromIntegral prec :: Double
    go :: Int -> Double -> Int
    go !n !logFact
      | logFact > target = n
      | otherwise        = go (n + 1) (logFact + logBase 10 (fromIntegral n))

-- | Binary-split the partial sum  S(a, b) = Σ_{k=a}^{b-1} 1/k!.
--   Returns (P, Q) with P/Q = S(a, b) exactly.
--
--   Convention (Brent-Salamin style): with p_k = 1, q_0 = 1, q_k = k for
--   k ≥ 1, we have 1/k! = 1 / (q_0 · q_1 · ⋯ · q_k). Define
--     S(a, b) = sum of those terms for k in [a, b)
--     Q(a, b) = q_a · q_{a+1} · ⋯ · q_{b-1}
--   then bsE returns the integer pair (S(a,b) · Q(a,b), Q(a,b)).
--   Recurrence:
--     leaf:  bsE(a, a+1) = (1, q_a)
--     merge: (PL, QL) ⊕ (PR, QR) = (PL · QR + PR, QL · QR)
--
--   The recursion has log₂(b - a) depth. At each level the bignum factors
--   roughly double in size and we do nLeaves/2^level multiplications, so
--   total work is O(M(prec) · log prec) — where M(prec) is the cost of one
--   prec-bit multiplication and is sub-quadratic in GMP.
bsE :: Int -> Int -> (Integer, Integer)
bsE !a !b
  | b - a == 1 =
      let !q = if a == 0 then 1 else fromIntegral a
      in (1, q)
  | otherwise =
      let !m = a + (b - a) `div` 2
          (!pl, !ql) = bsE a m
          (!pr, !qr) = bsE m b
          !p         = pl * qr + pr
          !q         = ql * qr
      in (p, q)

-- | decBlock decimal digits of e at fractional positions n .. n+decBlock-1
--   (zero-indexed; position 0 is the '7' right after the '2.'). Computes
--   one big scaledE, then slices out the window we care about — never
--   materialises the huge integer as a String.
eDigits :: Int -> String
eDigits n =
  let !workPrec = n + decBlock + precPadding
      !big      = scaledE workPrec
      !shifted  = big `div` (10 ^ precPadding)    -- drop padding tail
      !slice    = shifted `mod` (10 ^ decBlock)   -- keep our 100-digit window
      s         = show slice
  in replicate (decBlock - length s) '0' ++ s    -- left-pad if leading zeros

eAction :: BotAction GlobalState
eAction = BotAction
  { botActionName = "E"
  , matchMsg = onText (\_ txt ->
      let s = T.strip (T.toLower txt)
      in s == "e" || "e " `T.isPrefixOf` s)
  , runAction = \event _ -> case event of
      MessageCreate msg -> unless (userIsBot (messageAuthor msg)) $ do
        let raw = T.strip $ T.dropWhile (/= ' ') (messageContent msg)
            parsed
              | T.null raw = Just 0
              | otherwise  = readMaybe (T.unpack raw) :: Maybe Int
        case parsed of
          Nothing ->
            void $ sendMessageSafe "E" (messageChannelId msg)
              "Please provide a non-negative integer offset. Usage: e N (default 0)"
          Just n | n < 0 ->
            void $ sendMessageSafe "E" (messageChannelId msg)
              "Offset must be non-negative."
          Just n -> do
            let digs   = eDigits n
                prefix = if n == 0 then "2." else ""
                body   = T.concat
                  [ "e in decimal, positions ["
                  , T.pack (show n), "..", T.pack (show (n + decBlock - 1))
                  , "]:\n`", T.pack prefix, T.pack digs, "`"
                  ]
            void $ sendMessageSafe "E" (messageChannelId msg) body
      _ -> return ()
  , actionMemBudget = Just (2 * 1024 * 1024 * 1024)
  }
