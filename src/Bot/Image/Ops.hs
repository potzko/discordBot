{-|
Module      : Bot.Image.Ops
Description : Primitive image ops. Each op is a pure transformation wrapped
              into an 'ImageOp' (Image -> IO OpResult). Args are validated
              at dispatch time so the worker either gets a valid op or a
              parse error before any image work happens.

              Catalogue:
                * flip                       — vertical flip (top ↔ bottom)
                * flop                       — horizontal flip (left ↔ right)
                * invert                     — color invert (alpha preserved)
                * grayscale                  — BT.601 luma (alpha preserved)
                * rotate <degrees>           — integer-degree rotation
                                               (multiples of 90 exact;
                                                other angles bilinear)
                * stretch <axis> <percent>   — axis ∈ {0/x, 1/y};
                                               percent is integer ≥ 1 where
                                               100 = identity, 200 = 2×, 50 = ½×
                * interweave <ref> <n>       — <ref> is a URL or saved-name;
                                               resize to input dims, alternate
                                               n stripes of input + n of arg
                * save <name>                — terminal; persist the current
                                               image under <name> for later
                                               use in image-arg ops
                * magik                      — NotSoBot-style liquid rescale
                                               (50% → 75%; shrinks per call)
                * liquify                    — size-preserving sibling of
                                               magik (50% → 100%); good for
                                               iteration
                * magik2 / liquify2          — inverted variants: carve
                                               through the high-energy
                                               subject, preserve the flat
                                               background
                * wobble                     — sine-based per-pixel warp;
                                               content-agnostic uniform
                                               distortion
                * checksum                   — terminal; SHA-256 of PNG bytes
                * dims                       — terminal; "WxH" of result image
                * bytes                      — terminal; PNG byte count of result
                * gif <op> [args] <n>        — terminal; (n+1)-frame GIF made
                                               by iterating <op> on the input
                * gmagik                     — terminal; 16-frame, ~2 s
                                               size-preserving liquify gif
                * gmagik2                    — terminal; same shape as
                                               gmagik but using liquify2
                                               (carves the subject)
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
module Bot.Image.Ops
  ( -- * Primitives
    flipV
  , flop
  , invertOp
  , grayscaleOp
  , rotateOp
  , stretchOp
  , magikOp
  , liquifyOp
  , magik2Op
  , liquify2Op
  , wobbleOp
    -- * Terminal ops
  , checksumOp
  , dimsOp
  , bytesOp
  , saveOp
  , gifOp
  , gmagikOp
  , gmagik2Op
    -- * Image-arg ops
  , interweaveOp
    -- * Dispatch
  , dispatchOp
  , knownOpNames
    -- * Documentation
  , OpDoc(..)
  , primitiveDocs
  ) where

import Codec.Picture
  ( Image, PixelRGBA8(..)
  , imageWidth, imageHeight, pixelAt
  , generateImage, pixelMap
  )
import Data.Word (Word8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base16 as B16
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR

import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum)

import Bot.Image.Types (OpResult(..), ImageOp)
import Bot.Image.Codec
  ( downloadAttachment, decodeRGBA8, encodeRGBA8Png
  , palettizeFrame, encodePalettizedGif
  , newHttpManager
  )
import Bot.Image.SavedImages (saveNamedImage, loadNamedImage)
import Bot.Image.SeamCarve (magik, magik2, liquify, liquify2, resizeNearest)
import Bot.Image.StepCaps (primitive, compound)

-- | Distortion primitive: liquid-rescale to 50% then to 150% (NotSoBot
--   "magik"). Re-exported as an 'ImageOp' wrapper around 'SeamCarve.magik'.
magikOp :: Image PixelRGBA8 -> Image PixelRGBA8
magikOp = magik

-- | Distortion primitive: liquid-rescale to 50% then back to 100%.
--   Same content-aware distortion as 'magikOp', but final size = input
--   size so iteration (e.g. 'gmagikOp') doesn't accumulate shrinkage.
liquifyOp :: Image PixelRGBA8 -> Image PixelRGBA8
liquifyOp = liquify

-- | Inverted 'magikOp': same 50% → 75% ratio but max-seam carving, so
--   the subject (high-energy content) gets chewed up instead of the
--   flat background.
magik2Op :: Image PixelRGBA8 -> Image PixelRGBA8
magik2Op = magik2

-- | Inverted 'liquifyOp' for use inside 'gmagik2Op': same 75% → 100%
--   ratio but max-seam carving.
liquify2Op :: Image PixelRGBA8 -> Image PixelRGBA8
liquify2Op = liquify2

-- | Sine-based per-pixel warp. Each output pixel @(x, y)@ samples the
--   source at @(x + sin(2π·y/λ)·A, y + sin(2π·x/λ)·A)@, clamped to the
--   image. Amplitude A and wavelength λ scale with the shorter image
--   side so the visual character stays roughly the same across input
--   sizes (≈2.5 %% amplitude, ≈5 %% wavelength). Unlike seam carving,
--   this is content-agnostic — flat regions wobble just as much as
--   textured ones, which is the whole point.
wobbleOp :: Image PixelRGBA8 -> Image PixelRGBA8
wobbleOp img =
  let !w      = imageWidth  img
      !h      = imageHeight img
      !minDim = min w h
      !amp    = max 2 (minDim `div` 40)            :: Int
      !lambda = max 8 (minDim `div` 20)            :: Int
      !lambdaD = fromIntegral lambda               :: Double
      !ampD   = fromIntegral amp                   :: Double
      sample !x !y =
        let !xd = round (sin (fromIntegral y / lambdaD * 2 * pi) * ampD) :: Int
            !yd = round (sin (fromIntegral x / lambdaD * 2 * pi) * ampD) :: Int
            !xs = max 0 (min (w - 1) (x + xd))
            !ys = max 0 (min (h - 1) (y + yd))
        in pixelAt img xs ys
  in generateImage sample w h

-- | One row of the primitive-op help table.
data OpDoc = OpDoc
  { opDocName   :: !T.Text   -- ^ canonical lowercased name (matches the dispatcher)
  , opDocSyntax :: !T.Text   -- ^ syntax line, e.g. "rotate <degrees>"
  , opDocBlurb  :: !T.Text   -- ^ one-line description
  } deriving (Show)

-- | Single source of truth for the primitive op catalogue. The dispatcher
--   pattern-matches on names independently, but 'knownOpNames' (used by
--   the bot's reserved-name validation) and the @img help@ output are both
--   derived from this list — add a row here and the rest stays in sync.
--   Ordered roughly by category (geometric, color, image-arg, terminal)
--   so it reads top-to-bottom as a coherent menu, not alphabetically.
primitiveDocs :: [OpDoc]
primitiveDocs =
  [ -- geometric
    OpDoc "flip"
          "flip"
          "vertical flip (top <-> bottom)"
  , OpDoc "flop"
          "flop"
          "horizontal flip (left <-> right)"
  , OpDoc "rotate"
          "rotate <degrees>"
          "integer-degree rotation (multiples of 90 exact, others bilinear)"
  , OpDoc "stretch"
          "stretch <axis> <percent>"
          "axis 0/x or 1/y; percent 100=identity, 200=2x, 50=half"
    -- color
  , OpDoc "invert"
          "invert"
          "per-pixel color invert; alpha preserved"
  , OpDoc "grayscale"
          "grayscale"
          "BT.601 luma; alpha preserved"
    -- distortion
  , OpDoc "magik"
          "magik"
          "NotSoBot-style seam-carve liquid-rescale (50% then 150%); slow on big images"
  , OpDoc "liquify"
          "liquify"
          "size-preserving magik (50% then back to 100%); good for iteration"
  , OpDoc "magik2"
          "magik2"
          "inverted magik: max-seam carves the subject instead of the background"
  , OpDoc "liquify2"
          "liquify2"
          "size-preserving magik2; good for iteration inside gmagik2"
  , OpDoc "wobble"
          "wobble"
          "sine-based per-pixel warp; uniform distortion regardless of content"
    -- image-arg
  , OpDoc "interweave"
          "interweave <ref> <n>"
          "alternate stripes with another image (ref=URL or saved name); n stripes of each"
    -- terminal (produce OpText)
  , OpDoc "save"
          "save <name>"
          "terminal: persist current image to disk under <name>"
  , OpDoc "checksum"
          "checksum"
          "terminal: SHA-256 hex of PNG-encoded result"
  , OpDoc "dims"
          "dims"
          "terminal: WxH of result image"
  , OpDoc "bytes"
          "bytes"
          "terminal: encoded PNG byte count"
  , OpDoc "gif"
          "gif <op> [args...] <n>"
          "terminal: apply <op> n times to make an (n+1)-frame GIF (n<=32, canvas<=480px)"
  , OpDoc "gmagik"
          "gmagik"
          "terminal: 16-frame, ~2 s size-preserving liquify animation"
  , OpDoc "gmagik2"
          "gmagik2"
          "terminal: gmagik but using liquify2 (carves the subject, preserves background)"
  ]

-- | Vertical flip (top ↔ bottom).
flipV :: Image PixelRGBA8 -> Image PixelRGBA8
flipV img =
  let !w = imageWidth img
      !h = imageHeight img
  in generateImage (\x y -> pixelAt img x (h - 1 - y)) w h

-- | Horizontal flip (left ↔ right).
flop :: Image PixelRGBA8 -> Image PixelRGBA8
flop img =
  let !w = imageWidth img
      !h = imageHeight img
  in generateImage (\x y -> pixelAt img (w - 1 - x) y) w h

-- | Per-pixel color invert (alpha preserved).
invertOp :: Image PixelRGBA8 -> Image PixelRGBA8
invertOp = pixelMap inv
  where
    inv (PixelRGBA8 r g b a) =
      PixelRGBA8 (255 - r) (255 - g) (255 - b) a

-- | BT.601 luma grayscale (alpha preserved).
grayscaleOp :: Image PixelRGBA8 -> Image PixelRGBA8
grayscaleOp = pixelMap gray
  where
    gray (PixelRGBA8 r g b a) =
      let !y = 0.299 * fromIntegral r
             + 0.587 * fromIntegral g
             + 0.114 * fromIntegral b :: Double
          !y' = clampW8 (round y)
      in PixelRGBA8 y' y' y' a

clampW8 :: Int -> Word8
clampW8 n = fromIntegral (max 0 (min 255 n))

-- | Rotate by an integer number of degrees. Multiples of 90 use exact
--   integer rotations; other angles use bilinear interpolation around the
--   image center. Out-of-bounds samples are transparent.
rotateOp :: Int -> Image PixelRGBA8 -> Image PixelRGBA8
rotateOp deg img =
  let d  = deg `mod` 360
      d' = if d < 0 then d + 360 else d
  in case d' of
       0   -> img
       90  -> rotate90CW  img
       180 -> rotate180   img
       270 -> rotate90CCW img
       _   -> rotateBilinear (fromIntegral d') img

rotate90CW :: Image PixelRGBA8 -> Image PixelRGBA8
rotate90CW img =
  let !w = imageWidth img
      !h = imageHeight img
  in generateImage (\xo yo -> pixelAt img yo (h - 1 - xo)) h w

rotate180 :: Image PixelRGBA8 -> Image PixelRGBA8
rotate180 img =
  let !w = imageWidth img
      !h = imageHeight img
  in generateImage (\xo yo -> pixelAt img (w - 1 - xo) (h - 1 - yo)) w h

rotate90CCW :: Image PixelRGBA8 -> Image PixelRGBA8
rotate90CCW img =
  let !w = imageWidth img
      !h = imageHeight img
  in generateImage (\xo yo -> pixelAt img (w - 1 - yo) xo) h w

-- | Bilinear-sampled rotation around image center for off-axis angles.
rotateBilinear :: Double -> Image PixelRGBA8 -> Image PixelRGBA8
rotateBilinear deg img =
  let !w  = imageWidth img
      !h  = imageHeight img
      !th = deg * pi / 180
      !c  = cos th
      !s  = sin th
      corners = [ (0.0, 0.0)
                , (fromIntegral w, 0.0)
                , (fromIntegral w, fromIntegral h)
                , (0.0, fromIntegral h)
                ]
      rotated = [ (c*x - s*y, s*x + c*y) | (x, y) <- corners ]
      xs      = map fst rotated
      ys      = map snd rotated
      !minX   = minimum xs
      !maxX   = maximum xs
      !minY   = minimum ys
      !maxY   = maximum ys
      !newW   = max 1 (ceiling (maxX - minX))
      !newH   = max 1 (ceiling (maxY - minY))
      sample !xo !yo =
        -- Inverse-rotate output pixel back into input coords.
        let !ox = fromIntegral xo + minX
            !oy = fromIntegral yo + minY
            !xi =  c * ox + s * oy
            !yi = -s * ox + c * oy
        in bilinearSample img xi yi
  in generateImage sample newW newH

-- | Bilinear sample with transparent-outside-bounds.
bilinearSample :: Image PixelRGBA8 -> Double -> Double -> PixelRGBA8
bilinearSample img !x !y =
  let !w = imageWidth img
      !h = imageHeight img
      transparent = PixelRGBA8 0 0 0 0
  in if x < 0 || x > fromIntegral (w - 1) || y < 0 || y > fromIntegral (h - 1)
       then transparent
       else
         let !x0  = floor x :: Int
             !y0  = floor y :: Int
             !x1  = min (x0 + 1) (w - 1)
             !y1  = min (y0 + 1) (h - 1)
             !fx  = x - fromIntegral x0
             !fy  = y - fromIntegral y0
             p00 = pixelAt img x0 y0
             p10 = pixelAt img x1 y0
             p01 = pixelAt img x0 y1
             p11 = pixelAt img x1 y1
         in blend4 p00 p10 p01 p11 fx fy

blend4 :: PixelRGBA8 -> PixelRGBA8 -> PixelRGBA8 -> PixelRGBA8
       -> Double -> Double -> PixelRGBA8
blend4 (PixelRGBA8 r00 g00 b00 a00)
       (PixelRGBA8 r10 g10 b10 a10)
       (PixelRGBA8 r01 g01 b01 a01)
       (PixelRGBA8 r11 g11 b11 a11)
       !fx !fy =
  PixelRGBA8
    (interp r00 r10 r01 r11)
    (interp g00 g10 g01 g11)
    (interp b00 b10 b01 b11)
    (interp a00 a10 a01 a11)
  where
    interp p00 p10 p01 p11 =
      let !top = lerp1 (fromIntegral p00) (fromIntegral p10) fx
          !bot = lerp1 (fromIntegral p01) (fromIntegral p11) fx
          !mid = lerp1 top bot fy :: Double
      in clampW8 (round mid)
    lerp1 a b t = a * (1 - t) + b * t

-- | Stretch one axis by an integer percent (≥ 1).
--   100 = identity, 200 = 2× wider/taller, 50 = ½× wider/taller.
--   Nearest-neighbor sampling.
stretchOp :: Int -> Int -> Image PixelRGBA8 -> Either T.Text (Image PixelRGBA8)
stretchOp axis percent img
  | percent < 1 = Left "stretch percent must be >= 1"
  | axis /= 0 && axis /= 1 = Left "stretch axis must be 0 (x) or 1 (y)"
  | otherwise =
      let !w = imageWidth img
          !h = imageHeight img
          !newW = if axis == 0 then max 1 (w * percent `div` 100) else w
          !newH = if axis == 1 then max 1 (h * percent `div` 100) else h
          sample xo yo
            | axis == 0 = pixelAt img (min (w - 1) (xo * 100 `div` percent)) yo
            | otherwise = pixelAt img xo (min (h - 1) (yo * 100 `div` percent))
      in Right (generateImage sample newW newH)

-- | Per-frame delay used by 'gifOp', in 1/100 s units. 20 = 200 ms (5 fps),
--   slow enough to see successive iterations clearly.
gifDelayHundredths :: Int
gifDelayHundredths = 20

-- | Hard cap on frames the user can request from 'gif'. Each frame costs
--   one inner-op invocation plus palettisation; 32 keeps a 'gmagik' on a
--   reasonable image inside the 30 s overall pipeline cap.
gifMaxFrames :: Int
gifMaxFrames = 32

-- | Hard cap on the gif canvas's largest dimension. Inputs above this get
--   nearest-neighbour pre-shrunk to fit before frame collection starts,
--   so every frame's palettize / encode pass works on a bounded area.
--
--   Without this cap a 1920×1080 input runs ~2 M pixels through
--   'palettizeFrame' per frame, which is ~2 s per frame on its own — 16
--   frames busts the 30 s overall cap even when the inner op is free
--   (e.g. @gif flip 4@ on the same input took ~24 s pre-cap). 480 is
--   sized to keep a worst-case 32-frame gif under ~10 s while still
--   producing a Discord-respectable thumbnail; aspect ratio is preserved.
gifMaxDim :: Int
gifMaxDim = 480

-- | Compound op: apply 'inner' n times to 'input', collecting an (n+1)-
--   frame GIF (the original plus one frame per iteration). Each iteration
--   normalises the inner's output back to the original dimensions so all
--   frames share a canvas (what JuicyPixels's GIF encoder needs).
--
--   gifOp is dispatched as a 'compound' — it carries no outer per-step
--   cap of its own. The cap rides on 'inner' (which the dispatcher
--   wrapped with 'primitive'), so every iteration's inner call gets its
--   own fresh 2 GB rolling budget. Palettization, frame accumulation and
--   the final encode all run in gifOp's un-capped body; they're bounded
--   by the process heap (run.sh @-M10G@) and the overall 30 s pipeline
--   timeout instead.
--
--   Frames are palettized immediately on production so the eventual
--   encode pass is just a stitch of (idx, palette) pairs. If 'inner'
--   short-circuits (returns OpText / OpNone / OpGif) before n iterations,
--   we encode whatever frames we already collected.
gifOp :: ImageOp -> Int -> ImageOp
gifOp inner n0 = gifFramesWithDelay inner n0 gifDelayHundredths

-- | Underlying GIF compound: parameterised on the per-frame delay so
--   dedicated compounds (e.g. 'gmagikOp') can set their own timing
--   without going through the @gif@ user-facing syntax. The user-facing
--   @gif@ op is just this with the default delay.
gifFramesWithDelay :: ImageOp -> Int -> Int -> ImageOp
gifFramesWithDelay inner n0 delay rawInput
  | n0 < 1            = return (OpText "gif: count must be >= 1")
  | n0 > gifMaxFrames = return (OpText (T.pack ("gif: count must be <= " ++ show gifMaxFrames)))
  | otherwise = do
      let !input   = capGifCanvas rawInput
          !w       = imageWidth input
          !h       = imageHeight input
          !seedPal = palettizeFrame input
      frames <- collect (min n0 gifMaxFrames) inner w h [seedPal] input
      case encodePalettizedGif delay (reverse frames) of
        Right bs  -> return (OpGif bs)
        Left  err -> return (OpText ("gif: encode failed: " <> T.pack err))
  where
    -- 'acc' holds (idx, palette) pairs, newest-first.
    collect 0 _   _ _ acc _   = return acc
    collect k op !w !h acc cur = do
      r <- op cur                                  -- inner self-caps
      case r of
        OpImage next ->
          let !normalised = resizeNearest w h next
              !pal        = palettizeFrame normalised
          in collect (k - 1) op w h (pal : acc) normalised
        _ -> return acc                            -- non-image; stop

-- | Nearest-neighbour shrink the input so its largest dimension is at
--   most 'gifMaxDim'. Aspect ratio is preserved; inputs already within
--   the cap pass through unchanged.
capGifCanvas :: Image PixelRGBA8 -> Image PixelRGBA8
capGifCanvas img =
  let !w = imageWidth img
      !h = imageHeight img
      !m = max w h
  in if m <= gifMaxDim
       then img
       else let !scale = fromIntegral gifMaxDim / fromIntegral m :: Double
                !w'    = max 1 (round (scale * fromIntegral w))
                !h'    = max 1 (round (scale * fromIntegral h))
            in resizeNearest w' h' img

-- | Total frames in 'gmagikOp' (seed + iterations). 16 frames × 13/100s
--   delay = 208 hundredths = ~2.08 s, closest integer-delay match to
--   "display them over 2 seconds".
gmagikFrames :: Int
gmagikFrames = 16

-- | Per-frame delay for 'gmagikOp' in 1/100 s units.
--   See 'gmagikFrames' for the timing math.
gmagikDelayHundredths :: Int
gmagikDelayHundredths = 13

-- | Compound op: a 16-frame, ~2-second size-preserving liquid-distortion
--   GIF. Uses 'liquifyOp' (not 'magikOp') so the image stays at the
--   input dimensions across iterations — with 15 iterations of 'magikOp'
--   the canvas would compound a 25% shrink down to ~1% of input. Each
--   inner 'liquify' invocation self-caps via 'primitive'; gmagikOp
--   itself is a compound (no outer cap).
gmagikOp :: ImageOp
gmagikOp =
  gifFramesWithDelay (primitive (pureOp liquifyOp))
                     (gmagikFrames - 1)
                     gmagikDelayHundredths

-- | Inverted compound of 'gmagikOp': identical frame count and delay,
--   but the inner op is 'liquify2Op' so each iteration carves through
--   the high-energy subject instead of the flat background.
gmagik2Op :: ImageOp
gmagik2Op =
  gifFramesWithDelay (primitive (pureOp liquify2Op))
                     (gmagikFrames - 1)
                     gmagikDelayHundredths

-- | Terminal op: SHA-256 hex digest of the PNG-encoded result image.
--   Stable across same-input runs because the encoder is deterministic.
checksumOp :: ImageOp
checksumOp img = do
  let png = encodeRGBA8Png img
      digest = B16.encode (SHA256.hash png)
  return (OpText (TE.decodeUtf8 digest))

-- | Terminal op: "WxH" of the current pipeline image.
dimsOp :: ImageOp
dimsOp img =
  return (OpText (T.pack (show (imageWidth img) ++ "x" ++ show (imageHeight img))))

-- | Terminal op: PNG byte count of the current pipeline image.
bytesOp :: ImageOp
bytesOp img =
  let png = encodeRGBA8Png img
  in return (OpText (T.pack (show (B.length png) ++ " bytes")))

-- | Image-arg op: fetch the supplied ref (URL or saved-name), resize to
--   the input's dimensions, then alternate horizontal stripes between
--   input and fetched image. 'n' stripes of each (2n total).
interweaveOp :: T.Text -> Int -> ImageOp
interweaveOp ref n input
  | n < 1 = return (OpText "interweave: count must be >= 1")
  | otherwise = do
      mBytes <- resolveImageRef ref
      case mBytes of
        Nothing -> return (OpText ("interweave: couldn't resolve image \"" <> ref <> "\""))
        Just bs -> case decodeRGBA8 (BL.fromStrict bs) of
          Nothing     -> return (OpText "interweave: couldn't decode argument image")
          Just argImg -> return (OpImage (interweaveImages input argImg n))

-- | Resolve an image reference to PNG bytes. URLs (http(s)://…) get
--   downloaded; everything else is looked up in the saved-images store.
--   No fall-through between the two paths: a URL that can't be downloaded
--   does NOT then try to be interpreted as a saved name.
resolveImageRef :: T.Text -> IO (Maybe B.ByteString)
resolveImageRef ref
  | isUrlRef ref = do
      mgr <- newHttpManager
      mBytes <- downloadAttachment mgr ref
      return (fmap BL.toStrict mBytes)
  | otherwise = loadNamedImage ref

isUrlRef :: T.Text -> Bool
isUrlRef ref =
  "http://" `T.isPrefixOf` ref || "https://" `T.isPrefixOf` ref

-- | Terminal op: write the current pipeline image to disk under <name>.
--   Returns a confirmation (or failure) string so the user sees what
--   happened. Use 'interweave <name> <n>' later to feed it back in.
saveOp :: T.Text -> ImageOp
saveOp name input = do
  let png = encodeRGBA8Png input
  result <- saveNamedImage name png
  return $ case result of
    Right ()  -> OpText ("saved \"" <> name <> "\"")
    Left  err -> OpText ("save failed: " <> err)

interweaveImages :: Image PixelRGBA8 -> Image PixelRGBA8 -> Int -> Image PixelRGBA8
interweaveImages input argImg n =
  let !w        = imageWidth input
      !h        = imageHeight input
      !stripeH  = max 1 (h `div` (2 * n))
      argFitted = resizeNearest w h argImg
      sample x y =
        let !stripe = y `div` stripeH
        in if even stripe
             then pixelAt input    x y
             else pixelAt argFitted x y
  in generateImage sample w h

-- | Convert a (name, args) tuple to a ready-to-run 'ImageOp', or return
--   a parse error. Primitives go through 'primitive' (self-cap each
--   invocation); compounds go through 'compound' (no self-cap; their
--   internal primitive calls cap themselves).
dispatchOp :: T.Text -> [T.Text] -> Either T.Text ImageOp
dispatchOp name args = case (T.toLower name, args) of
  -- pure primitives
  ("flip",      [])  -> Right (primitive (pureOp flipV))
  ("flop",      [])  -> Right (primitive (pureOp flop))
  ("invert",    [])  -> Right (primitive (pureOp invertOp))
  ("grayscale", [])  -> Right (primitive (pureOp grayscaleOp))
  ("rotate", [d]) -> do
    n <- prefix "rotate" (parseInt d)
    Right (primitive (pureOp (rotateOp n)))
  ("stretch", [a, p]) -> do
    axis    <- prefix "stretch" (parseAxis a)
    percent <- prefix "stretch" (parseInt p)
    Right (primitive (checkedOp (stretchOp axis percent)))
  ("magik",      []) -> Right (primitive (pureOp magikOp))
  ("liquify",    []) -> Right (primitive (pureOp liquifyOp))
  ("magik2",     []) -> Right (primitive (pureOp magik2Op))
  ("liquify2",   []) -> Right (primitive (pureOp liquify2Op))
  ("wobble",     []) -> Right (primitive (pureOp wobbleOp))
  -- terminal primitives (produce OpText as their *success* result)
  ("checksum",  []) -> Right (primitive checksumOp)
  ("dims",      []) -> Right (primitive dimsOp)
  ("bytes",     []) -> Right (primitive bytesOp)
  ("save", [nameArg]) -> do
    n <- prefix "save" (parseImageName nameArg)
    Right (primitive (saveOp n))
  -- compound (orchestrator): each inner call is itself a capped primitive
  ("gif", gifArgs) | length gifArgs >= 2 -> do
    let !nTok        = last gifArgs
        !innerTokens = init gifArgs
    n <- prefix "gif" (parseInt nTok)
    innerOp <- case innerTokens of
      (innerName : innerOpArgs) ->
        case dispatchOp innerName innerOpArgs of
          Right op  -> Right op
          Left  err -> Left ("gif: inner op: " <> err)
      [] -> Left "gif: empty inner op"
    Right (compound (gifOp innerOp n))
  ("gmagik",     []) -> Right (compound gmagikOp)
  ("gmagik2",    []) -> Right (compound gmagik2Op)
  -- image-arg primitive
  ("interweave", [r, k]) -> do
    ref <- prefix "interweave" (parseImageRef r)
    n   <- prefix "interweave" (parseInt k)
    Right (primitive (interweaveOp ref n))
  -- arity errors
  ("flip",       _) -> Left "flip takes no arguments"
  ("flop",       _) -> Left "flop takes no arguments"
  ("invert",     _) -> Left "invert takes no arguments"
  ("grayscale",  _) -> Left "grayscale takes no arguments"
  ("rotate",     _) -> Left "rotate takes one int argument: <degrees>"
  ("stretch",    _) -> Left "stretch takes two ints: <axis 0|1> <percent>"
  ("magik",      _) -> Left "magik takes no arguments"
  ("liquify",    _) -> Left "liquify takes no arguments"
  ("magik2",     _) -> Left "magik2 takes no arguments"
  ("liquify2",   _) -> Left "liquify2 takes no arguments"
  ("wobble",     _) -> Left "wobble takes no arguments"
  ("checksum",   _) -> Left "checksum takes no arguments"
  ("dims",       _) -> Left "dims takes no arguments"
  ("bytes",      _) -> Left "bytes takes no arguments"
  ("save",       _) -> Left "save takes one arg: <name> (letters, digits, _, -)"
  ("gif",        _) -> Left "gif syntax: gif <op> [op-args ...] <count>"
  ("gmagik",     _) -> Left "gmagik takes no arguments"
  ("gmagik2",    _) -> Left "gmagik2 takes no arguments"
  ("interweave", _) -> Left "interweave takes two args: <url-or-saved-name> <int>"
  _ -> Left ("unknown op: " <> name)

-- | Derived from 'primitiveDocs' so adding a new op only requires
--   touching one place.
knownOpNames :: [T.Text]
knownOpNames = map opDocName primitiveDocs

prefix :: T.Text -> Either T.Text a -> Either T.Text a
prefix tag (Left e)  = Left (tag <> ": " <> e)
prefix _   (Right a) = Right a

-- | Wrap a pure transformation as an 'ImageOp'. Used by ops that never fail.
pureOp :: (Image PixelRGBA8 -> Image PixelRGBA8) -> ImageOp
pureOp f img = return (OpImage (f img))

-- | Wrap a transformation that may surface an explicit error message.
checkedOp :: (Image PixelRGBA8 -> Either T.Text (Image PixelRGBA8)) -> ImageOp
checkedOp f img = return $ case f img of
  Left  t -> OpText t
  Right i -> OpImage i

parseAxis :: T.Text -> Either T.Text Int
parseAxis t = case T.toLower (T.strip t) of
  "0" -> Right 0
  "x" -> Right 0
  "1" -> Right 1
  "y" -> Right 1
  _   -> Left ("axis must be 0/x or 1/y, got: " <> t)

parseInt :: T.Text -> Either T.Text Int
parseInt t = case TR.signed TR.decimal (T.strip t) of
  Right (n, rest) | T.null rest -> Right n
  _ -> Left ("expected integer, got: " <> t)

-- | An image ref is either a URL (http(s)://…) or a saved-image name
--   (alphanumeric / underscore / hyphen). The runtime resolver decides
--   which path to take based on the prefix.
parseImageRef :: T.Text -> Either T.Text T.Text
parseImageRef t =
  let s = T.strip t
  in if T.null s
       then Left "empty image reference"
       else if "http://" `T.isPrefixOf` s || "https://" `T.isPrefixOf` s
              then Right s
              else if T.all isValidNameChar s
                     then Right (T.toLower s)
                     else Left ("expected URL or saved-image name (letters/digits/_/-), got: " <> t)

-- | A saved-image name (no URL accepted here — save is always to disk).
parseImageName :: T.Text -> Either T.Text T.Text
parseImageName t =
  let s = T.strip t
  in if T.null s
       then Left "empty name"
       else if T.all isValidNameChar s
              then Right (T.toLower s)
              else Left ("name must be letters/digits/_/-, got: " <> t)

isValidNameChar :: Char -> Bool
isValidNameChar c = isAlphaNum c || c == '_' || c == '-'
