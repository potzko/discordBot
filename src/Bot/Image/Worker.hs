{-|
Module      : Bot.Image.Worker
Description : Discord-facing wrapper around 'Bot.Image.Pipeline'. Owns the
              bounded job queue and the single consumer thread; delegates
              all decode/op/encode work to the pure-IO pipeline core so the
              same logic can be exercised from a CLI test binary.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Bot.Image.Worker
  ( ImageWorker
  , newImageWorker
  , startWorkerThread
  , submitJob
  ) where

import Bot.Image.Types
import Bot.Image.Codec (newHttpManager)
import Bot.Image.Pipeline
import Bot.Image.ChannelCache (ImageCache, CachedImage(..), trackAndPush)
import Bot.Image.SourceResolver (resolveImageSource)

import Discord (DiscordHandle, DiscordHandler, restCall)
import Discord.Types (ChannelId)
import Discord.Requests (ChannelRequest(CreateMessage, CreateMessageDetailed))
import Discord.Internal.Rest.Channel (MessageDetailedOpts(..))

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import Numeric.Natural (Natural)

import Control.Concurrent.STM (TBQueue, atomically, newTBQueue, readTBQueue, writeTBQueue, isFullTBQueue)
import Control.Concurrent.Async (async)
import Control.Monad (forever, void)
import Control.Monad.Trans.Reader (runReaderT)
import qualified Control.Exception as E
import System.Timeout (timeout)

import Network.HTTP.Client (Manager)

-- | The queue + HTTP manager are created at boot ('newImageWorker'); the
--   consumer thread is spawned later by 'startWorkerThread' once we have
--   a 'DiscordHandle' (available inside 'discordOnStart').
--
--   The worker also holds a reference to the 'ImageCache' so it can stash
--   the PNG bytes of every successful upload — chained pipelines that
--   later resolve to this output get the bytes directly, no re-download.
data ImageWorker = ImageWorker
  { workerQueue :: !(TBQueue Job)
  , workerHttp  :: !Manager
  , workerCache :: !ImageCache
  }

-- | At most this many pending jobs; further submits get a "busy" reply.
queueCap :: Natural
queueCap = 8

newImageWorker :: ImageCache -> IO ImageWorker
newImageWorker cache = do
  q   <- atomically (newTBQueue queueCap)
  mgr <- newHttpManager
  return (ImageWorker q mgr cache)

startWorkerThread :: ImageWorker -> DiscordHandle -> IO ()
startWorkerThread w handle = void $ async (workerLoop w handle)

-- | Enqueue a job. Returns False if the queue is at capacity.
submitJob :: ImageWorker -> Job -> IO Bool
submitJob w job = atomically $ do
  full <- isFullTBQueue (workerQueue w)
  if full
    then return False
    else do
      writeTBQueue (workerQueue w) job
      return True

workerLoop :: ImageWorker -> DiscordHandle -> IO ()
workerLoop w handle = forever $ do
  job <- atomically (readTBQueue (workerQueue w))
  -- Catch-all so a crash on one job can't kill the worker thread.
  r <- E.try (processJob w handle job)
  case r of
    Right () -> return ()
    Left (e :: E.SomeException) -> do
      putStrLn $ "[ImageWorker] job crashed: " ++ show e
      inDiscord handle (replyText (jobChannel job) "something went wrong")

processJob :: ImageWorker -> DiscordHandle -> Job -> IO ()
processJob w handle job = do
  let chan = jobChannel job
  mResolved <- resolveSource w handle (jobSource job)
  case mResolved of
    Nothing  ->
      inDiscord handle (replyText chan
        "no image found (attach one, reply to one, or post one earlier in this channel)")
    Just src -> do
      result <- runPipelineOnSource w src (jobOps job)
      case result of
        PipelineImage png      -> do
          -- Stash the bytes for future pipelines AND force the channel into
          -- the cache: bot uploads must always be findable by the source
          -- resolver, otherwise commands that don't trigger tracking (like
          -- `img profile @user`) leave the channel untracked and the next
          -- pipeline pays the full history-fetch cost.
          trackAndPush (workerCache w) chan (CachedBytes png)
          inDiscord handle (uploadFile chan "output.png" png)
        PipelineGif   gif      ->
          -- We don't cache animated outputs (only stills go into the channel
          -- ring as CachedBytes — those are decoded directly as
          -- single-frame PixelRGBA8). A user wanting to feed a gmagik back in
          -- should re-post or use a still source.
          inDiscord handle (uploadFile chan "output.gif" gif)
        PipelineText  t        -> inDiscord handle (replyText chan t)
        PipelineDownloadFailed -> inDiscord handle (replyText chan "couldn't download image")
        PipelineFailed         -> inDiscord handle (replyText chan "something went wrong")

-- | Resolve a 'JobSource' to a concrete URL or bytes. For
--   'JobSourceMessage', this hops into 'DiscordHandler' to walk
--   attachment / reply / channel-cache on the WORKER thread (this is the
--   architectural fix that moved REST-blocking source resolution off the
--   main event-handling thread). Bounded with a 15-second timeout so a
--   wedged Discord REST call can't pin the worker on one job forever.
resolveSource :: ImageWorker -> DiscordHandle -> JobSource -> IO (Maybe JobSource)
resolveSource w handle (JobSourceMessage msg) = do
  mResult <- timeout sourceResolveMicros $
    runReaderT (resolveImageSource (workerCache w) msg) handle
  return (maybe Nothing id mResult)
resolveSource _ _ src@JobSourceUrl{}   = return (Just src)
resolveSource _ _ src@JobSourceBytes{} = return (Just src)

-- | Worker-side timeout on source resolution.
sourceResolveMicros :: Int
sourceResolveMicros = 15 * 1000 * 1000

-- | Run the pipeline on a concrete (already-resolved) source. The
--   'JobSourceMessage' branch is unreachable here — 'resolveSource'
--   has converted it to URL or Bytes before we get here.
runPipelineOnSource :: ImageWorker -> JobSource -> [ImageOp] -> IO PipelineResult
runPipelineOnSource w (JobSourceUrl url)   ops = runPipelineOnUrl (workerHttp w) url ops
runPipelineOnSource _ (JobSourceBytes bs)  ops = runPipelineOnBytes ops (BL.fromStrict bs)
runPipelineOnSource _ (JobSourceMessage _) _   = return PipelineFailed

inDiscord :: DiscordHandle -> DiscordHandler () -> IO ()
inDiscord handle h = runReaderT h handle

replyText :: ChannelId -> T.Text -> DiscordHandler ()
replyText chan txt = void $ restCall (CreateMessage chan txt)

-- | Upload bytes as a single attachment with the given filename. Used for
--   both PNG (still pipeline output) and GIF (animated pipeline output).
uploadFile :: ChannelId -> T.Text -> B.ByteString -> DiscordHandler ()
uploadFile chan name bytes =
  void $ restCall (CreateMessageDetailed chan (uploadOpts name bytes))

-- | Built by hand to avoid depending on data-default just for this field.
uploadOpts :: T.Text -> B.ByteString -> MessageDetailedOpts
uploadOpts name bytes = MessageDetailedOpts
  { messageDetailedContent         = ""
  , messageDetailedTTS             = False
  , messageDetailedEmbeds          = Nothing
  , messageDetailedFile            = Just (name, bytes)
  , messageDetailedAllowedMentions = Nothing
  , messageDetailedReference       = Nothing
  , messageDetailedComponents      = Nothing
  , messageDetailedStickerIds      = Nothing
  }
