{-|
Module      : Bot.Image.Codec
Description : Thin wrappers around JuicyPixels and http-client for the image
              pipeline. Every entry point swallows its own errors and returns
              either Nothing or a generic OpResult — the bot never echoes a
              categorised HTTP/decode error.
-}

{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
module Bot.Image.Codec
  ( newHttpManager
  , downloadAttachment
  , decodeRGBA8
  , encodeRGBA8Png
  , encodeRGBA8Gif
  , palettizeFrame
  , encodePalettizedGif
  ) where

import Codec.Picture
  ( Image, PixelRGBA8(..), PixelRGB8(..), Pixel8
  , decodeImage, convertRGBA8, encodePng
  , pixelMap
  )
import Codec.Picture.ColorQuant (palettize, defaultPaletteOptions)
import Codec.Picture.Gif (GifLooping(LoopingForever), encodeGifImages)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import Network.HTTP.Client
  ( Manager
  , newManager
  , parseRequest
  , httpLbs
  , responseBody
  , responseStatus
  )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusIsSuccessful)
import qualified Control.Exception as E

-- | One TLS-capable Manager is reused across all downloads (it pools
--   connections to the Discord CDN). Created once at worker init.
newHttpManager :: IO Manager
newHttpManager = newManager tlsManagerSettings

-- | Fetch a URL and return its body, or Nothing if anything in the path
--   fails (DNS, TLS, non-2xx, parse). The caller maps Nothing to a generic
--   "couldn't download image" reply.
downloadAttachment :: Manager -> T.Text -> IO (Maybe BL.ByteString)
downloadAttachment mgr url = do
  result <- E.try $ do
    req <- parseRequest (T.unpack url)
    resp <- httpLbs req mgr
    if statusIsSuccessful (responseStatus resp)
      then return (Just (responseBody resp))
      else return Nothing
  case result :: Either E.SomeException (Maybe BL.ByteString) of
    Right x -> return x
    Left _  -> return Nothing

-- | Decode PNG/JPEG/GIF/BMP/TIFF and normalise to RGBA8 (the pipeline's
--   internal pixel format). Nothing on any decode failure.
decodeRGBA8 :: BL.ByteString -> Maybe (Image PixelRGBA8)
decodeRGBA8 bs = case decodeImage (BL.toStrict bs) of
  Left _    -> Nothing
  Right dyn -> Just (convertRGBA8 dyn)

-- | PNG output: the pipeline always emits PNG regardless of the input
--   format. Strict ByteString because discord-haskell's
--   'messageDetailedFile' takes one.
encodeRGBA8Png :: Image PixelRGBA8 -> B.ByteString
encodeRGBA8Png = BL.toStrict . encodePng

-- | Animated GIF output. Each frame is palettized independently (each
--   frame gets its own 256-colour palette via 'palettize'); animation
--   loops forever; per-frame delay is in 1/100 s units (so 20 = 200 ms,
--   5 fps). Returns @Left@ if JuicyPixels rejects the frame list, e.g.
--   if frames have mismatched dimensions — the 'gif' op normalises that
--   itself, so this should only ever fire on programmer error.
--
--   Internally this palettises lazily, which can spike allocation on the
--   encode pass when there are many frames. Higher-order ops like
--   'gifOp' that build long animations should prefer the
--   'palettizeFrame' + 'encodePalettizedGif' pair so palettisation cost
--   is spread across the iterations.
encodeRGBA8Gif :: Int -> [Image PixelRGBA8] -> Either String B.ByteString
encodeRGBA8Gif delay frames =
  encodePalettizedGif delay (map palettizeFrame frames)

-- | Palettize a single RGBA8 frame for use with 'encodePalettizedGif'.
--   Returns @(indexed, palette)@ — the indexed image is 1 byte/pixel,
--   the palette is up to 256 RGB entries.
palettizeFrame :: Image PixelRGBA8 -> (Image Pixel8, Image PixelRGB8)
palettizeFrame img =
  let !rgb           = pixelMap dropAlpha img
      !(!idx, !pal)  = palettize defaultPaletteOptions rgb
  in (idx, pal)
  where
    dropAlpha (PixelRGBA8 r g b _) = PixelRGB8 r g b

-- | Encode pre-palettized frames. Cheap relative to 'encodeRGBA8Gif'
--   because palettization (the bulk of the allocation) has already
--   happened.
encodePalettizedGif
  :: Int                                       -- ^ delay in 1/100 s units
  -> [(Image Pixel8, Image PixelRGB8)]         -- ^ pre-palettized frames
  -> Either String B.ByteString
encodePalettizedGif delay framesWithPalettes =
  let gifFrames = [(pal, delay, idx) | (idx, pal) <- framesWithPalettes]
  in case encodeGifImages LoopingForever gifFrames of
       Left  err   -> Left err
       Right lazyB -> Right (BL.toStrict lazyB)
