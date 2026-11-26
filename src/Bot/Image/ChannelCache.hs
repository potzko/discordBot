{-|
Module      : Bot.Image.ChannelCache
Description : Per-channel ring of recently-posted images, used as the
              fallback image source when a pipeline invocation has no
              attachment and no reply target. The ring is initialised
              LAZILY — populated on the first image-pipeline invocation in
              a given channel by scanning up to 'cacheCap' recent messages.
              Once a channel is tracked, new images observed via the
              event stream (or uploaded by the bot itself) are pushed onto
              the front; the oldest entries are evicted at the cap.

              Bot uploads cache the actual PNG bytes (we already have them
              in hand); everything else caches just the URL and re-downloads
              on demand. Discord CDN URLs can expire, but treating the
              re-download failure as "couldn't download image" is good
              enough for Phase 2.x.
-}

{-# LANGUAGE OverloadedStrings #-}
module Bot.Image.ChannelCache
  ( ImageCache
  , CachedImage(..)
  , newImageCache
  , isTracked
  , peekLatest
  , pushIfTracked
  , trackAndPush
  , trackAndPopulate
  , cacheCap
  ) where

import Discord.Types (ChannelId)
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import qualified Data.ByteString as B
import qualified Data.Text as T
import Control.Concurrent.STM

-- | One image in the channel ring. Bot uploads cache bytes (no need to
--   re-download from the CDN); user uploads just cache the URL.
data CachedImage
  = CachedUrl   !T.Text       -- ^ Discord CDN URL — re-download on use
  | CachedBytes !B.ByteString -- ^ PNG bytes already in hand (bot's own output)
  deriving (Show)

-- | Cap on entries per channel. At 1000 entries × ~80 bytes-per-URL plus
--   a handful of cached byte payloads, this is bounded enough to keep in
--   memory without further accounting.
cacheCap :: Int
cacheCap = 1000

-- | Per-channel ring; newest at the front.
newtype ChannelRing = ChannelRing { ringSeq :: Seq.Seq CachedImage }

insertImage :: CachedImage -> ChannelRing -> ChannelRing
insertImage img r =
  let s = img Seq.<| ringSeq r
  in ChannelRing (Seq.take cacheCap s)

newtype ImageCache = ImageCache (TVar (M.Map ChannelId (TVar ChannelRing)))

newImageCache :: IO ImageCache
newImageCache = atomically (ImageCache <$> newTVar M.empty)

-- | Has this channel been initialised? (i.e., has any image-pipeline
--   command fired in it?)
isTracked :: ImageCache -> ChannelId -> IO Bool
isTracked (ImageCache top) chan = atomically $ do
  m <- readTVar top
  return (M.member chan m)

-- | Newest cached image for a channel, or Nothing if untracked / empty.
peekLatest :: ImageCache -> ChannelId -> IO (Maybe CachedImage)
peekLatest (ImageCache top) chan = atomically $ do
  m <- readTVar top
  case M.lookup chan m of
    Nothing -> return Nothing
    Just rv -> do
      ring <- readTVar rv
      return $ case Seq.viewl (ringSeq ring) of
        Seq.EmptyL -> Nothing
        x Seq.:< _ -> Just x

-- | Push a new image to the front IF the channel is already tracked.
--   Untracked channels are a no-op — we never auto-initialise from the
--   event stream. Initialisation only happens on demand (see
--   'trackAndPopulate').
pushIfTracked :: ImageCache -> ChannelId -> CachedImage -> IO ()
pushIfTracked (ImageCache top) chan img = atomically $ do
  m <- readTVar top
  case M.lookup chan m of
    Nothing -> return ()
    Just rv -> modifyTVar' rv (insertImage img)

-- | Push a new image; if the channel isn't tracked yet, start tracking
--   it with this image as the sole initial entry. Use this for the bot's
--   own uploads — they MUST land in cache regardless of whether the
--   channel was previously tracked, so follow-up commands compose. The
--   classic example is @img profile @user@ then @img gmagik@: profile
--   doesn't go through 'resolveImageSource' (no tracking trigger), so
--   the avatar would otherwise be invisible to the cache until something
--   else forced a history fetch.
trackAndPush :: ImageCache -> ChannelId -> CachedImage -> IO ()
trackAndPush (ImageCache top) chan img = atomically $ do
  m <- readTVar top
  case M.lookup chan m of
    Just rv -> modifyTVar' rv (insertImage img)
    Nothing -> do
      rv <- newTVar (ChannelRing (Seq.singleton img))
      writeTVar top (M.insert chan rv m)

-- | First-time tracking of a channel: install an initial ring populated
--   with the given list (newest first). Subsequent calls in the same
--   channel are no-ops so concurrent commands don't double-fill.
trackAndPopulate :: ImageCache -> ChannelId -> [CachedImage] -> IO ()
trackAndPopulate (ImageCache top) chan imgs = atomically $ do
  m <- readTVar top
  case M.lookup chan m of
    Just _  -> return ()      -- already initialised
    Nothing -> do
      let initial = ChannelRing (Seq.fromList (take cacheCap imgs))
      rv <- newTVar initial
      writeTVar top (M.insert chan rv m)
