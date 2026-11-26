{-|
Module      : Bot.Pi
Description : Discord command printing a block of hex digits of pi starting at
              a user-supplied offset, computed via the Bailey-Borwein-Plouffe
              (BBP) spigot algorithm. Hex output is intentional: users can pipe
              it through `rebase` to convert to another base.
|-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts #-}
module Bot.Pi (piAction) where

import Discord.Types
import Control.Monad (forM, void, unless)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import qualified Data.Text as T
import Data.Char (intToDigit, toUpper)
import Data.Bits (shiftR, (.&.))
import Data.Word (Word64)
import Text.Read (readMaybe)
import Bot.Util (sendMessageSafe)
import Bot.Types

-- | Number of hex digits emitted per command invocation.
hexBlock :: Int
hexBlock = 100

-- | Hex digits taken from each BBP evaluation. Double precision yields ~13
--   reliable hex digits; we keep a wide margin so accumulator noise from large
--   offsets (~N flop additions) cannot corrupt the kept prefix.
chunkSize :: Int
chunkSize = 7

-- | Modular exponentiation on Word64. Handles m == 1 (everything ≡ 0).
--   Caller must ensure m < 2^32 so that (b * b) cannot overflow Word64;
--   for BBP the modulus is (8k+j) ≤ 8N+6, so this holds for any N < ~5e8.
--   INLINE is required: without it, GHC leaves `go` as a separate recursive
--   function that returns a boxed Word64, allocating ~16 bytes per iteration.
--   With INLINE the call site specialises and the hot loop is fully unboxed.
{-# INLINE modPow #-}
modPow :: Word64 -> Word64 -> Word64 -> Word64
modPow _ _ 1 = 0
modPow base e m = go (base `mod` m) e 1
  where
    go !_ 0  !acc = acc
    go !b !k !acc
      | k .&. 1 == 1 = go ((b * b) `mod` m) (k `shiftR` 1) ((acc * b) `mod` m)
      | otherwise    = go ((b * b) `mod` m) (k `shiftR` 1) acc

-- | frac(16^p * π) for p ∈ {pos, pos+δ, …, pos+(count-1)·δ}, returned in order.
--
--   Amortises modPow across chunks. Observation: for fixed (k, j), the value
--   r_{p,k,j} = 16^(p - k) mod (8k+j) evolves between successive chunks by a
--   constant multiplier  m_{k,j} = 16^δ mod (8k+j).
--
--     r_{p+δ, k, j} = (r_{p,k,j} * m_{k,j}) mod (8k+j)
--
--   So we do ONE full modPow per (k, j) — to bootstrap r at the first chunk
--   that covers k — then `count - 1` cheap modular multiplications to walk
--   through later chunks. Each k contributes its 4 j-shares to every chunk
--   that includes it as we go.
--
--   Total cost drops from O(count · N · log N) (naïve: a full bbpSum per
--   chunk) to O(N · log N + N · count). For N=10⁶ and count≈15 that's a
--   ~8–10× speedup.
--
--   Accumulator memory: 4 · count Doubles in an unboxed STUArray. O(count),
--   not O(N) — we never materialise the r-vector itself, just stream k.
bbpFracs :: Int -> Int -> Int -> [Double]
bbpFracs pos δ count
  | count <= 0 = []
  | otherwise  = runST work
  where
    maxN = pos + (count - 1) * δ
    δW   = fromIntegral δ :: Word64
    js   = [1, 4, 5, 6] :: [Int]
    ixOf :: Int -> Int -> Int
    ixOf jIdx i = jIdx * count + i

    work :: forall s. ST s [Double]
    work = do
      accs <- newArray (0, 4 * count - 1) 0 :: ST s (STUArray s Int Double)
      mapM_ (processJ accs) (zip [0..3] js)
      forM [0 .. count - 1] (combineChunk accs)
      where
        processJ :: STUArray s Int Double -> (Int, Int) -> ST s ()
        processJ accs (jIdx, j) = goK 0
          where
            goK !k
              | k > maxN  = return ()
              | otherwise = do
                  let denom  = fromIntegral (8 * k + j) :: Word64
                      denomD = fromIntegral denom :: Double
                      mK     = modPow 16 δW denom
                      i0     = if k <= pos
                                  then 0
                                  else (k - pos + δ - 1) `div` δ
                      p0     = pos + i0 * δ
                      rFirst = modPow 16 (fromIntegral (p0 - k)) denom
                      spread !i !r
                        | i >= count = return ()
                        | otherwise  = do
                            let ix = ixOf jIdx i
                            cur <- readArray accs ix
                            let next  = cur + fromIntegral r / denomD
                                next' = next - fromIntegral (floor next :: Int)
                            writeArray accs ix next'
                            spread (i + 1) ((r * mK) `mod` denom)
                  spread i0 rFirst
                  goK (k + 1)

        combineChunk :: STUArray s Int Double -> Int -> ST s Double
        combineChunk accs chunkIdx = do
          let p = pos + chunkIdx * δ
          s1 <- readArray accs (ixOf 0 chunkIdx)
          s4 <- readArray accs (ixOf 1 chunkIdx)
          s5 <- readArray accs (ixOf 2 chunkIdx)
          s6 <- readArray accs (ixOf 3 chunkIdx)
          let backJ jj = sum (takeWhile (> 1e-17)
                [ 16 ** fromIntegral (p - k) / fromIntegral (8 * k + jj)
                | k <- [p + 1 .. p + 40]
                ])
              s1' = s1 + backJ 1
              s4' = s4 + backJ 4
              s5' = s5 + backJ 5
              s6' = s6 + backJ 6
              raw = 4 * s1' - 2 * s4' - s5' - s6'
              shifted = raw - fromIntegral (floor raw :: Int)
          return (if shifted < 0 then shifted + 1 else shifted)

-- | Extract c hex digits from a fractional Double, MSB first.
extractHex :: Int -> Double -> String
extractHex 0 _ = []
extractHex c x =
  let y  = x * 16
      d  = floor y :: Int
      d' = max 0 (min 15 d)
  in toUpper (intToDigit d') : extractHex (c - 1) (y - fromIntegral d')

-- | `total` hex digits of pi starting at position `pos`. Computes all chunks
--   in one amortised ST pass, then renders.
piHex :: Int -> Int -> String
piHex pos total
  | total <= 0 = []
  | otherwise  =
      let count = (total + chunkSize - 1) `div` chunkSize
          fracs = bbpFracs pos chunkSize count
      in take total (concatMap (extractHex chunkSize) fracs)

piAction :: BotAction GlobalState
piAction = BotAction
  { botActionName = "Pi"
  , matchMsg = onText (\_ txt ->
      let s = T.strip (T.toLower txt)
      in s == "pi" || "pi " `T.isPrefixOf` s)
  , runAction = \event _ -> case event of
      MessageCreate msg -> unless (userIsBot (messageAuthor msg)) $ do
        let raw = T.strip $ T.dropWhile (/= ' ') (messageContent msg)
            parsed
              | T.null raw = Just 0
              | otherwise  = readMaybe (T.unpack raw) :: Maybe Int
        case parsed of
          Nothing ->
            void $ sendMessageSafe "Pi" (messageChannelId msg)
              "Please provide a non-negative integer offset. Usage: pi N (default 0)"
          Just n | n < 0 ->
            void $ sendMessageSafe "Pi" (messageChannelId msg)
              "Offset must be non-negative."
          Just n -> do
            let digs   = piHex n hexBlock
                prefix = if n == 0 then "3." else ""
                body   = T.concat
                  [ "pi in hex, positions ["
                  , T.pack (show n), "..", T.pack (show (n + hexBlock - 1))
                  , "]:\n`", T.pack prefix, T.pack digs, "`"
                  ]
            void $ sendMessageSafe "Pi" (messageChannelId msg) body
      _ -> return ()
  , actionMemBudget = Just (2 * 1024 * 1024 * 1024)
  }
