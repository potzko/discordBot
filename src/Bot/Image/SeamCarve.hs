{-|
Module      : Bot.Image.SeamCarve
Description : Content-aware resizing via seam carving — the algorithm
              behind the NotSoBot "magik" effect.

              The cost function is **forward energy** per
              Rubinstein/Shamir/Avidan (SIGGRAPH 2008): each pixel's
              contribution is the gradient that *removing* it would
              introduce, not the gradient that's already there. The
              effect is that consecutive seams can't pile into the same
              flat region — sitting next door to a previously-removed
              seam would create a sharp left-right step that forward
              energy directly penalises.

              We deliberately do NOT add a "recently-touched" routing
              penalty on top. Tried; made things visibly worse — flat
              regions (avatar backgrounds, plain skies) have nothing
              for the carve to chew on regardless, so pushing seams
              away from them just forces the carving into textured
              foreground and the flat block stands out *more* against
              an over-mangled surround. Seam carving inherently
              preserves low-energy regions; that's the algorithm.

              Public API:

                magik           — the full effect: rescale to 50%×50%,
                                  then back up to 150%×150% (so the
                                  final image is 75%×75% of the
                                  original).
                liquify         — size-preserving sibling of 'magik'
                                  that ends back at 100%×100%. Used by
                                  the 'gmagik' gif so iteration doesn't
                                  compound a shrink across frames.
                magik2,
                liquify2        — inverted variants: instead of finding
                                  the *lowest*-cost seam each step
                                  (which preserves textured / important
                                  pixels and chews through the flat
                                  background), they find the *highest*-
                                  cost seam — carving directly through
                                  high-information content and leaving
                                  the flat background intact. Same
                                  ratios as the non-2 counterparts.
                liquidRescale,
                liquidRescaleMax — single-shot resizers used by the
                                  magik functions but exposed in case
                                  other primitives want either mode.

              All other helpers in this module are internal.
-}

{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Bot.Image.SeamCarve
  ( magik
  , magik2
  , liquify
  , liquify2
  , liquidRescale
  , liquidRescaleMax
  , resizeNearest
  ) where

import Codec.Picture
  ( Image
  , PixelRGBA8(..)
  , imageWidth
  , imageHeight
  , pixelAt
  , generateImage
  )
import Data.Array.ST (runSTUArray, newArray, readArray, writeArray)
import Data.Array.Unboxed (UArray, (!))
import Control.Monad (forM_)

-- | Soft cap on the largest dimension we'll seam-carve. Inputs above this
--   get nearest-neighbour pre-shrunk to fit, *then* go through the actual
--   seam-carve. The naive algorithm here is O((W+H)·W·H) in both time and
--   cumulative allocation; at 256 we land around ~600 MB allocation and
--   ~250 ms wall — well inside the per-step 2s + 2GB worker caps. At
--   Discord-typical 1024×1024 we'd burn ~30 GB cumulative which trips the
--   step cap immediately, so the pre-shrink is what makes 'magik' actually
--   work on a real attachment instead of just on test fixtures.
magikMaxDim :: Int
magikMaxDim = 256

-- | NotSoBot-style "magik": liquid-rescale down to 50%×50% then up by
--   150% on each axis, which lands at 75%×75% of the (possibly
--   pre-shrunk) input. The two rounds of content-aware resizing are
--   what create the cursed, melted-geometry look.
magik :: Image PixelRGBA8 -> Image PixelRGBA8
magik raw =
  let !rw = imageWidth raw
      !rh = imageHeight raw
      !img =
        if max rw rh > magikMaxDim
          then let (!sw, !sh) = shrinkToMax rw rh magikMaxDim
               in resizeNearest sw sh raw
          else raw
      !w  = imageWidth img
      !h  = imageHeight img
      !w1 = max 1 (w `div` 2)             -- 50% of (pre-shrunk) input
      !h1 = max 1 (h `div` 2)
      !w2 = max 1 ((w1 * 3) `div` 2)      -- 150% of half = 75% of (pre-shrunk)
      !h2 = max 1 ((h1 * 3) `div` 2)
  in liquidRescale w2 h2 (liquidRescale w1 h1 img)

-- | Inverted 'magik' — same 50%→75% ratio, but each seam picked is the
--   *most* expensive path instead of the cheapest. Forward energy still
--   defines cost per cell; we just maximise over predecessors. The
--   visual result is the dual of magik: high-energy regions (the
--   subject's face, edges) get carved directly through, while flat
--   backgrounds are preserved. Useful when standard magik leaves the
--   subject too intact.
magik2 :: Image PixelRGBA8 -> Image PixelRGBA8
magik2 raw =
  let !rw = imageWidth raw
      !rh = imageHeight raw
      !img =
        if max rw rh > magikMaxDim
          then let (!sw, !sh) = shrinkToMax rw rh magikMaxDim
               in resizeNearest sw sh raw
          else raw
      !w  = imageWidth img
      !h  = imageHeight img
      !w1 = max 1 (w `div` 2)
      !h1 = max 1 (h `div` 2)
      !w2 = max 1 ((w1 * 3) `div` 2)
      !h2 = max 1 ((h1 * 3) `div` 2)
  in liquidRescaleMax w2 h2 (liquidRescaleMax w1 h1 img)

-- | Size-preserving counterpart to 'magik' tuned for *iteration* (the
--   'gmagik' gif). Where 'magik' does an aggressive shrink-to-50%
--   then grow back, 'liquify' shrinks only to 75% before growing back
--   to 100% — half as many seams carved + inserted per call. The
--   character of magik comes from the round-trip distortion, not from
--   any single seam, so trimming the round-trip makes each frame
--   gentler. Over 15 gmagik iterations that compounds to roughly half
--   the accumulated avgPixel blurring, which keeps the central
--   high-energy subject (faces, etc.) from collapsing into the "low
--   data square" it would otherwise become.
liquify :: Image PixelRGBA8 -> Image PixelRGBA8
liquify raw =
  let !rw = imageWidth raw
      !rh = imageHeight raw
      !img =
        if max rw rh > magikMaxDim
          then let (!sw, !sh) = shrinkToMax rw rh magikMaxDim
               in resizeNearest sw sh raw
          else raw
      !w  = imageWidth img
      !h  = imageHeight img
      !w1 = max 1 ((w * 3) `div` 4)   -- shrink to 75% (was 50%)
      !h1 = max 1 ((h * 3) `div` 4)
  in liquidRescale w h (liquidRescale w1 h1 img)

-- | Inverted 'liquify' — same 75% → 100% ratio, but max-seam rather
--   than min-seam. Used by the 'gmagik2' gif so each frame chews
--   through the textured subject instead of the flat background.
liquify2 :: Image PixelRGBA8 -> Image PixelRGBA8
liquify2 raw =
  let !rw = imageWidth raw
      !rh = imageHeight raw
      !img =
        if max rw rh > magikMaxDim
          then let (!sw, !sh) = shrinkToMax rw rh magikMaxDim
               in resizeNearest sw sh raw
          else raw
      !w  = imageWidth img
      !h  = imageHeight img
      !w1 = max 1 ((w * 3) `div` 4)
      !h1 = max 1 ((h * 3) `div` 4)
  in liquidRescaleMax w h (liquidRescaleMax w1 h1 img)

-- | Scale (w, h) down so the larger axis equals 'maxD', preserving
--   aspect ratio. Never returns 0 in either axis.
shrinkToMax :: Int -> Int -> Int -> (Int, Int)
shrinkToMax !w !h !maxD =
  let !scale = fromIntegral maxD / fromIntegral (max w h) :: Double
      !w'    = max 1 (round (scale * fromIntegral w))
      !h'    = max 1 (round (scale * fromIntegral h))
  in (w', h')

-- | Plain nearest-neighbour resize. Cheap; we use it for the magik
--   pre-shrink and for per-frame normalisation in the 'gif' op. The
--   seam-carving primitives below want a *content-aware* resize — this
--   isn't it.
resizeNearest :: Int -> Int -> Image PixelRGBA8 -> Image PixelRGBA8
resizeNearest !tw !th src =
  let !sw = imageWidth src
      !sh = imageHeight src
  in generateImage
       (\x y -> pixelAt src
                  (min (sw - 1) (x * sw `div` tw))
                  (min (sh - 1) (y * sh `div` th)))
       tw th

-- | Min-seam (standard, low-energy first) vs max-seam (inverted,
--   high-energy first) carving. Switches the polarity of every
--   predecessor compare in the DP and seam-backtrack.
data SeamMode = MinSeam | MaxSeam
  deriving (Eq, Show)

-- | Single-axis-at-a-time liquid rescale. Width is brought to 'tw' first
--   (by carving or inserting vertical seams) then height to 'th' (by
--   carving or inserting horizontal seams). The axis order is arbitrary
--   but consistent.
liquidRescale :: Int -> Int -> Image PixelRGBA8 -> Image PixelRGBA8
liquidRescale = liquidRescaleMode MinSeam

-- | Inverted 'liquidRescale' — picks the *highest*-cost seam at every
--   step instead of the lowest. Same DP scaffolding, mode flipped.
liquidRescaleMax :: Int -> Int -> Image PixelRGBA8 -> Image PixelRGBA8
liquidRescaleMax = liquidRescaleMode MaxSeam

liquidRescaleMode :: SeamMode -> Int -> Int -> Image PixelRGBA8 -> Image PixelRGBA8
liquidRescaleMode mode tw th = liquidRescaleH mode th . liquidRescaleW mode tw

liquidRescaleW :: SeamMode -> Int -> Image PixelRGBA8 -> Image PixelRGBA8
liquidRescaleW mode target img
  | w == target = img
  | w >  target = liquidRescaleW mode target (carveOneCol mode img)
  | otherwise   = liquidRescaleW mode target (insertOneCol mode img)
  where !w = imageWidth img

liquidRescaleH :: SeamMode -> Int -> Image PixelRGBA8 -> Image PixelRGBA8
liquidRescaleH mode target img
  | h == target = img
  | h >  target = liquidRescaleH mode target (carveOneRow mode img)
  | otherwise   = liquidRescaleH mode target (insertOneRow mode img)
  where !h = imageHeight img

------------------------------------------------------------------------
-- Energy

pixDiff :: PixelRGBA8 -> PixelRGBA8 -> Int
pixDiff (PixelRGBA8 r1 g1 b1 _) (PixelRGBA8 r2 g2 b2 _) =
  let !dr = absDiff r1 r2
      !dg = absDiff g1 g2
      !db = absDiff b1 b2
  in dr + dg + db
  where
    absDiff a b = abs (fromIntegral a - fromIntegral b :: Int)

-- | Three-way extremum (min for MinSeam, max for MaxSeam). Used inside
--   the DP to combine the three candidate predecessor costs.
extremeOf3 :: SeamMode -> Int -> Int -> Int -> Int
extremeOf3 MinSeam a b c = min a (min b c)
extremeOf3 MaxSeam a b c = max a (max b c)

-- | Wrong-side "infinity" sentinel for predecessors that don't exist
--   (no left/right parent at the column boundary). +bigCost for
--   MinSeam (so 'min' ignores it), -bigCost for MaxSeam (so 'max' does).
boundarySentinel :: SeamMode -> Int
boundarySentinel MinSeam =  bigCost
boundarySentinel MaxSeam = -bigCost

-- | True iff @a@ is at least as good as @b@ under the mode. Used to
--   pick parents during seam backtracking; '<= for MinSeam', '>= for MaxSeam'.
noWorseThan :: SeamMode -> Int -> Int -> Bool
noWorseThan MinSeam a b = a <= b
noWorseThan MaxSeam a b = a >= b

-- | Strict "better than" — used to update the running argmin/argmax of
--   the bottom row when scanning for the seam's start column.
strictlyBetter :: SeamMode -> Int -> Int -> Bool
strictlyBetter MinSeam a b = a < b
strictlyBetter MaxSeam a b = a > b

------------------------------------------------------------------------
-- Cumulative cost and seam finding (forward energy)

-- | Forward-energy "infinity" — used as a sentinel for the cost of
--   transitions that don't exist (no left parent at x=0, no right at
--   x=w-1). @maxBound \`div\` 2@ so we don't overflow when added to a
--   real predecessor cost.
bigCost :: Int
bigCost = maxBound `div` 2

-- | Cumulative cost matrix for vertical seams under forward energy.
--   Each cell stores the minimum total cost of any seam ENDING at
--   (x, y) — where the cost of including pixel (x, y) is the gradient
--   that removing it would introduce given the seam's direction of
--   approach. Three transition costs:
--
--     cU = |I(x-1, y) - I(x+1, y)|                            (from directly above)
--     cL = cU + |I(x, y-1) - I(x-1, y)|                       (from upper-left)
--     cR = cU + |I(x, y-1) - I(x+1, y)|                       (from upper-right)
--
--   The DP picks the cheapest of (M[x-1, y-1] + cL, M[x, y-1] + cU,
--   M[x+1, y-1] + cR). Border-column predecessors that don't exist are
--   masked with 'bigCost' so they're never picked.
cumulativeCost :: SeamMode -> Image PixelRGBA8 -> UArray (Int, Int) Int
cumulativeCost mode img = runSTUArray $ do
  let !w = imageWidth img
      !h = imageHeight img
      !sent = boundarySentinel mode
  arr <- newArray ((0, 0), (w - 1, h - 1)) 0
  -- Row 0: no parent yet, so the seam hasn't accumulated any cost.
  forM_ [0 .. w - 1] $ \x ->
    writeArray arr (x, 0) 0
  -- Rows 1..h-1: forward-energy DP step.
  forM_ [1 .. h - 1] $ \y ->
    forM_ [0 .. w - 1] $ \x -> do
      let !pL_x = if x > 0     then x - 1 else x
          !pR_x = if x < w - 1 then x + 1 else x
          !pL  = pixelAt img pL_x y
          !pR  = pixelAt img pR_x y
          !pU  = pixelAt img x (y - 1)
          !cU  = pixDiff pL pR
          !cL  = cU + pixDiff pU pL
          !cR  = cU + pixDiff pU pR
      prevC <- readArray arr (x, y - 1)
      candL <- if x > 0
                 then (+ cL) <$> readArray arr (x - 1, y - 1)
                 else return sent
      candR <- if x < w - 1
                 then (+ cR) <$> readArray arr (x + 1, y - 1)
                 else return sent
      let !candC = prevC + cU
          !mn    = extremeOf3 mode candC candL candR
      writeArray arr (x, y) mn
  return arr

-- | Backtrack from the extremal value in the bottom row (smallest for
--   MinSeam, largest for MaxSeam) to recover the column index at each
--   y. Forward energy requires the source image too, because picking
--   the right parent at each row means recomputing the same
--   per-direction transition cost the DP used. Output array indexed
--   by row, value is column.
findSeamVert :: SeamMode -> Image PixelRGBA8 -> UArray (Int, Int) Int -> Int -> Int -> UArray Int Int
findSeamVert mode img costs !w !h = runSTUArray $ do
  let !sent = boundarySentinel mode
  seam <- newArray (0, h - 1) 0
  let !startX = bestBottom 1 0 (costs ! (0, h - 1))
  writeArray seam (h - 1) startX
  -- Walk up; at each step recompute forward-energy transition costs to
  -- decide which of the three predecessors gave the cell its extremum.
  forM_ (reverse [0 .. h - 2]) $ \y -> do
    curX <- readArray seam (y + 1)
    let !pL_x = if curX > 0     then curX - 1 else curX
        !pR_x = if curX < w - 1 then curX + 1 else curX
        !pL  = pixelAt img pL_x (y + 1)
        !pR  = pixelAt img pR_x (y + 1)
        !pU  = pixelAt img curX y
        !cU  = pixDiff pL pR
        !cL  = cU + pixDiff pU pL
        !cR  = cU + pixDiff pU pR
        !candC = (costs ! (curX, y)) + cU
        !candL = if curX > 0     then (costs ! (curX - 1, y)) + cL else sent
        !candR = if curX < w - 1 then (costs ! (curX + 1, y)) + cR else sent
        !pick
          | noWorseThan mode candL candC && noWorseThan mode candL candR = curX - 1
          | noWorseThan mode candC candR                                 = curX
          | otherwise                                                    = curX + 1
    writeArray seam y pick
  return seam
  where
    bestBottom !x !bestX !bestV
      | x >= w   = bestX
      | otherwise =
          let !v = costs ! (x, h - 1)
          in if strictlyBetter mode v bestV
               then bestBottom (x + 1) x v
               else bestBottom (x + 1) bestX bestV

------------------------------------------------------------------------
-- Seam application

-- | Remove a vertical seam: at each row y, drop column 'seam ! y'. The
--   output is one column narrower.
removeVerticalSeam :: Image PixelRGBA8 -> UArray Int Int -> Image PixelRGBA8
removeVerticalSeam img seam =
  let !w = imageWidth img
      !h = imageHeight img
  in generateImage
       (\x y ->
          let !sx = seam ! y
          in if x < sx then pixelAt img x y else pixelAt img (x + 1) y)
       (w - 1) h

-- | Insert a vertical seam by duplicating the seam pixel, averaged with
--   its right neighbour. The output is one column wider. We don't try to
--   spread seams across the image; the next iteration finds whatever the
--   current min seam is, which is exactly the kind of clustering magik
--   wants.
insertVerticalSeam :: Image PixelRGBA8 -> UArray Int Int -> Image PixelRGBA8
insertVerticalSeam img seam =
  let !w = imageWidth img
      !h = imageHeight img
  in generateImage
       (\x y ->
          let !sx = seam ! y
          in if x <= sx
               then pixelAt img x y
               else if x == sx + 1
                 then avgPixel (pixelAt img sx y)
                               (pixelAt img (min (w - 1) (sx + 1)) y)
                 else pixelAt img (x - 1) y)
       (w + 1) h

avgPixel :: PixelRGBA8 -> PixelRGBA8 -> PixelRGBA8
avgPixel (PixelRGBA8 r1 g1 b1 a1) (PixelRGBA8 r2 g2 b2 a2) =
  PixelRGBA8 (mid r1 r2) (mid g1 g2) (mid b1 b2) (mid a1 a2)
  where
    mid a b = fromIntegral ((fromIntegral a + fromIntegral b) `div` 2 :: Int)

-- | One column shrink: find the extremal-cost vertical seam (cheapest
--   under MinSeam, costliest under MaxSeam) and remove it.
carveOneCol :: SeamMode -> Image PixelRGBA8 -> Image PixelRGBA8
carveOneCol mode img =
  let !w     = imageWidth img
      !h     = imageHeight img
      !costs = cumulativeCost mode img
      !seam  = findSeamVert mode img costs w h
  in removeVerticalSeam img seam

-- | One column grow: find the extremal-cost vertical seam and duplicate it.
insertOneCol :: SeamMode -> Image PixelRGBA8 -> Image PixelRGBA8
insertOneCol mode img =
  let !w     = imageWidth img
      !h     = imageHeight img
      !costs = cumulativeCost mode img
      !seam  = findSeamVert mode img costs w h
  in insertVerticalSeam img seam

------------------------------------------------------------------------
-- Horizontal seams via transposition

-- | Swap rows and columns. Used to reuse the vertical-seam machinery
--   for horizontal seams. Cheap for the sizes we typically deal with.
transposeImg :: Image PixelRGBA8 -> Image PixelRGBA8
transposeImg img =
  let !w = imageWidth img
      !h = imageHeight img
  in generateImage (\x y -> pixelAt img y x) h w

carveOneRow :: SeamMode -> Image PixelRGBA8 -> Image PixelRGBA8
carveOneRow mode = transposeImg . carveOneCol mode . transposeImg

insertOneRow :: SeamMode -> Image PixelRGBA8 -> Image PixelRGBA8
insertOneRow mode = transposeImg . insertOneCol mode . transposeImg
