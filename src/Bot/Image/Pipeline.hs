{-|
Module      : Bot.Image.Pipeline
Description : Pure-IO image pipeline core, with NO Discord dependencies.
              Take a pipeline-text string + raw input bytes (or a URL) and
              get back either PNG bytes, an explicit error message, or a
              generic failure. The Discord worker is a thin shell around
              this; a CLI tool can hit the same entry points for offline
              testing.

              Pipeline shape:  decode → op1 → op2 → … → encode (PNG)
              Each step runs under a per-step 2s timeout and a per-step
              1 GiB allocation cap. The whole pipeline runs under a 30s
              overall cap.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Bot.Image.Pipeline
  ( PipelineResult(..)
  , runPipelineOnBytes
  , runPipelineOnUrl
  , resolvePipelineText
  ) where

import Bot.Image.Types
import Bot.Image.Codec
import Bot.Image.Ops (dispatchOp)
import Bot.Image.StepCaps (perStepMicros, perStepBytes, overallMicros, runStepOp)

import Codec.Picture (Image, PixelRGBA8)

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T

import Control.Monad (void)
import qualified Control.Exception as E
import System.Timeout (timeout)
import GHC.Conc (setAllocationCounter, enableAllocationLimit, disableAllocationLimit)
-- runStepOp + per-step caps live in Bot.Image.StepCaps so that
-- Bot.Image.Ops can reach them without creating a Pipeline ↔ Ops cycle.
-- This module re-uses runStepOp only for the decode + encode framing
-- steps; ops in the user-supplied pipeline self-cap (primitives) or
-- pass-through (compounds), set up at dispatch time.

import Network.HTTP.Client (Manager)

-- | Outcome of a full pipeline run. 'PipelineFailed' collapses decode
--   failure / step timeout / allocation cap / op returned 'OpNone' / any
--   thrown exception — the bot maps it to "something went wrong".
data PipelineResult
  = PipelineImage !B.ByteString    -- ^ success: PNG bytes
  | PipelineGif   !B.ByteString    -- ^ success: GIF bytes (from a terminal gif op)
  | PipelineText  !T.Text          -- ^ explicit message from an op
  | PipelineDownloadFailed         -- ^ couldn't fetch the source URL
  | PipelineFailed                 -- ^ generic failure
  deriving (Show)

-- | Resolve a pipeline-text string into a list of 'ImageOp'. Syntax for
--   Phase 2 is intentionally minimal:
--
--     <pipeline> ::= <op> ( '|' <op> )*
--     <op>       ::= <name> ( <arg> )*
--
--   Whitespace separates an op's name from its positional args. The empty
--   string is the identity pipeline (echo through the codec).
--
--   The named-pipeline / publish DSL (Phase 3) will live in front of this
--   layer: resolve a user-supplied name to its stored op-string, then call
--   this function on that string.
resolvePipelineText :: T.Text -> Either T.Text [ImageOp]
resolvePipelineText txt
  | T.null (T.strip txt) = Right []
  | otherwise            = traverse parseSegment (T.splitOn "|" txt)
  where
    parseSegment seg =
      case T.words (T.strip seg) of
        []          -> Left "empty op segment between |"
        (name:args) -> dispatchOp name args

-- | Run a pipeline on raw input bytes. Discord-free; the Discord worker
--   and the CLI test binary both go through here.
runPipelineOnBytes :: [ImageOp] -> BL.ByteString -> IO PipelineResult
runPipelineOnBytes ops bytes = do
  mResult <- timeout overallMicros $ do
    decoded <- runStepOp (return $ case decodeRGBA8 bytes of
      Just img -> OpImage img
      Nothing  -> OpNone)
    afterOps <- stepOps ops decoded
    encodeFinal afterOps
  case mResult of
    Just r  -> return r
    Nothing -> return PipelineFailed   -- overall 30s cap

-- | Convenience: download the URL then run the pipeline on the body.
runPipelineOnUrl :: Manager -> T.Text -> [ImageOp] -> IO PipelineResult
runPipelineOnUrl mgr url ops = do
  mBytes <- downloadAttachment mgr url
  case mBytes of
    Nothing    -> return PipelineDownloadFailed
    Just bytes -> runPipelineOnBytes ops bytes

-- | Run each op in the dispatched-pipeline order. Ops are *not* wrapped
--   here — primitives carry their own per-step cap (via 'primitive' at
--   dispatch time), compounds run un-capped at this layer and cap their
--   internal primitive calls instead. See 'Bot.Image.StepCaps'.
stepOps :: [ImageOp] -> OpResult -> IO OpResult
stepOps _         OpNone        = return OpNone
stepOps _         (OpText t)    = return (OpText t)
stepOps _         (OpGif bs)    = return (OpGif bs)
stepOps []        r@OpImage{}   = return r
stepOps (op:rest) (OpImage img) = do
  res <- op img
  stepOps rest res

encodeFinal :: OpResult -> IO PipelineResult
encodeFinal OpNone        = return PipelineFailed
encodeFinal (OpText t)    = return (PipelineText t)
encodeFinal (OpGif bs)    = return (PipelineGif bs)
encodeFinal (OpImage img) = do
  mPng <- runStepEncode img
  return $ case mPng of
    Just bs -> PipelineImage bs
    Nothing -> PipelineFailed

-- | Encode the final image to PNG under its own per-step bracket.
--   Doesn't go through 'runStepOp' because that path returns 'OpResult'
--   and we need the raw bytes; the bracket logic here is intentionally
--   parallel to 'runStepOp' so encode gets the same 2 s + 2 GB budget.
runStepEncode :: Image PixelRGBA8 -> IO (Maybe B.ByteString)
runStepEncode img = do
  r <- E.try $ timeout perStepMicros $
    E.bracket_
      (do setAllocationCounter perStepBytes
          enableAllocationLimit)
      disableAllocationLimit
      (do let bs = encodeRGBA8Png img
          void (E.evaluate (B.length bs))
          return bs)
  case r :: Either E.SomeException (Maybe B.ByteString) of
    Right (Just bs) -> return (Just bs)
    _               -> return Nothing
