{-|
Module      : Bot.Image.SourceResolver
Description : Find the image to feed into a pipeline. Resolution order:

                1. an image attachment on the invoking message
                2. an image attachment on the replied-to message
                   (recursing through reply chains, depth-capped)
                3. the newest image in the per-channel cache (lazily
                   initialised on first use by scanning recent history)

              Returns a 'JobSource' so callers downstream get raw bytes
              when we already have them (cached bot outputs) and a URL
              otherwise.
-}

{-# LANGUAGE OverloadedStrings #-}
module Bot.Image.SourceResolver
  ( resolveImageSource
  , isImageAttachment
  ) where

import Discord (DiscordHandler, restCall)
import Discord.Types
  ( Attachment(..)
  , Message(..)
  , MessageReference(..)
  , ChannelId
  , MessageId
  )
import Discord.Requests (ChannelRequest(GetChannelMessage, GetChannelMessages))
import Discord.Internal.Rest.Channel (MessageTiming(BeforeMessage))

import qualified Data.Text as T
import Data.Maybe (mapMaybe, listToMaybe)
import Control.Monad.IO.Class (liftIO)

import Bot.Image.Types (JobSource(..))
import Bot.Image.ChannelCache
  ( ImageCache, CachedImage(..)
  , isTracked, peekLatest, trackAndPopulate, cacheCap
  )

-- | True iff an attachment's filename ends in a common image extension.
--   We check the filename (not width/height) because Discord also fills
--   in dimensions for videos.
isImageAttachment :: Attachment -> Bool
isImageAttachment att =
  let name = T.toLower (attachmentFilename att)
      exts = [".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp", ".tiff"]
  in any (`T.isSuffixOf` name) exts

-- | Max hops up the reply chain before giving up and falling through to
--   channel history. Discord references can't form cycles in practice but
--   capping is defensive.
maxReplyHops :: Int
maxReplyHops = 10

-- | Find a usable source for the pipeline. Returns 'Nothing' if every
--   resolution step came up empty.
resolveImageSource
  :: ImageCache
  -> Message            -- ^ the invoking message (caption already validated)
  -> DiscordHandler (Maybe JobSource)
resolveImageSource cache msg = do
  case firstImage (messageAttachments msg) of
    Just att -> return (Just (JobSourceUrl (attachmentUrl att)))
    Nothing  -> do
      mFromReply <- walkReply maxReplyHops (messageChannelId msg) msg
      case mFromReply of
        Just s  -> return (Just s)
        Nothing -> resolveFromCache cache (messageChannelId msg) (messageId msg)

-- | First image-like attachment, or Nothing.
firstImage :: [Attachment] -> Maybe Attachment
firstImage = listToMaybe . filter isImageAttachment

-- | Walk the reply chain until an image is found, a non-reply is reached,
--   or the hop budget runs out. Each hop is one REST call.
walkReply
  :: Int        -- ^ remaining hop budget
  -> ChannelId  -- ^ channel of the original invocation (we lookup within it)
  -> Message
  -> DiscordHandler (Maybe JobSource)
walkReply hops chan msg
  | hops <= 0 = return Nothing
  | otherwise =
      case messageReference msg >>= referenceMessageId of
        Nothing    -> return Nothing
        Just refId -> do
          -- If Discord inlined the referenced message we can skip the REST
          -- round-trip entirely.
          case messageReferencedMessage msg of
            Just inlined -> tryInline inlined
            Nothing      -> tryFetch refId
  where
    tryInline inlined = case firstImage (messageAttachments inlined) of
      Just att -> return (Just (JobSourceUrl (attachmentUrl att)))
      Nothing  -> walkReply (hops - 1) chan inlined
    tryFetch refId = do
      eMsg <- restCall (GetChannelMessage (chan, refId))
      case eMsg of
        Left  _  -> return Nothing
        Right rm -> case firstImage (messageAttachments rm) of
          Just att -> return (Just (JobSourceUrl (attachmentUrl att)))
          Nothing  -> walkReply (hops - 1) chan rm

-- | Final fallback: the channel's image cache. On first use in a channel
--   we initialise it by fetching up to 'cacheCap' recent messages and
--   indexing every image attachment we see.
resolveFromCache
  :: ImageCache
  -> ChannelId
  -> MessageId     -- ^ the invoking message; we anchor history BEFORE it
  -> DiscordHandler (Maybe JobSource)
resolveFromCache cache chan msgId = do
  tracked <- liftIO (isTracked cache chan)
  if tracked
    then liftIO (peekLatest cache chan) >>= return . fmap cachedToSource
    else do
      initial <- fetchRecentImageAttachments chan msgId
      liftIO (trackAndPopulate cache chan initial)
      latest <- liftIO (peekLatest cache chan)
      return (fmap cachedToSource latest)

cachedToSource :: CachedImage -> JobSource
cachedToSource (CachedUrl   u) = JobSourceUrl u
cachedToSource (CachedBytes b) = JobSourceBytes b

-- | Fetch up to 'cacheCap' messages of recent history before the
--   invocation point and project image attachments to 'CachedUrl' entries
--   (newest first). Discord caps a single GetChannelMessages at 100
--   results, so we paginate.
fetchRecentImageAttachments
  :: ChannelId
  -> MessageId
  -> DiscordHandler [CachedImage]
fetchRecentImageAttachments chan beforeId = do
  msgs <- fetchPages maxPages chan beforeId
  return $
    mapMaybe attachmentToCached $
      concatMap messageAttachments msgs
  where
    maxPages = (cacheCap + 99) `div` 100   -- 1000 → 10 pages

-- | Paginate older messages by anchoring each call to the oldest message
--   of the previous batch. Stops when the budget is exhausted or Discord
--   returns no more.
fetchPages
  :: Int        -- ^ remaining page budget
  -> ChannelId
  -> MessageId  -- ^ fetch strictly older than this id
  -> DiscordHandler [Message]
fetchPages 0 _    _      = return []
fetchPages n chan before = do
  eBatch <- restCall (GetChannelMessages chan (100, BeforeMessage before))
  case eBatch of
    Left  _     -> return []
    Right []    -> return []
    Right batch -> do
      let oldestId = messageId (last batch)
      rest <- fetchPages (n - 1) chan oldestId
      return (batch ++ rest)

attachmentToCached :: Attachment -> Maybe CachedImage
attachmentToCached att
  | isImageAttachment att = Just (CachedUrl (attachmentUrl att))
  | otherwise             = Nothing
