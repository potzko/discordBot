{-|
Module      : Bot.Image.Types
Description : Core types for the image-pipeline worker. 'OpResult' is the
              three-way return shape every image op uses: image success,
              expected-error text, or 'OpNone' for any unexpected failure
              (turned into a generic "something went wrong" by the worker).
-}

{-# LANGUAGE OverloadedStrings #-}
module Bot.Image.Types
  ( OpResult(..)
  , ImageOp
  , JobSource(..)
  , Job(..)
  ) where

import Codec.Picture (Image, PixelRGBA8)
import Discord.Types (ChannelId, Message)
import qualified Data.ByteString as B
import qualified Data.Text as T

data OpResult
  = OpImage !(Image PixelRGBA8)
  | OpText  !T.Text
  | OpGif   !B.ByteString
  -- ^ Encoded GIF bytes. Produced by terminal ops that build animations
  -- (the 'gif' op iterates an inner applicative N times and stitches the
  -- frames into a GIF). Like 'OpText', it ends the chain — the worker
  -- uploads it as a .gif file and ignores any downstream ops.
  | OpNone

-- | An op transforms an image (or fails). IO because the worker installs
--   per-step time/allocation caps on the same thread that runs the op.
--   Terminal ops (e.g. 'checksum') return 'OpText' as their *success*
--   payload — the worker short-circuits the rest of the pipeline on Text
--   and forwards the string to Discord verbatim.
type ImageOp = Image PixelRGBA8 -> IO OpResult

-- | The pipeline's input. Three shapes:
--
--   * 'JobSourceUrl' — a URL to download (user attachments, channel
--     history, avatar URLs from @img profile@).
--   * 'JobSourceBytes' — raw bytes already in hand (e.g. cached from a
--     previous bot upload).
--   * 'JobSourceMessage' — defer source resolution to the worker. The
--     worker calls 'resolveImageSource' on its own thread, which keeps
--     the Discord-event-handling main thread free of REST-blocking
--     history-fetch work. Used for all normal pipeline invocations
--     where the source comes from attachment / reply / channel cache.
data JobSource
  = JobSourceUrl     !T.Text
  | JobSourceBytes   !B.ByteString
  | JobSourceMessage !Message

-- | One pipeline invocation queued for the worker.
--   'jobOps' = [] is the identity pipeline (decode → re-encode → upload).
data Job = Job
  { jobChannel :: !ChannelId
  , jobSource  :: !JobSource
  , jobOps     :: ![ImageOp]
  }
