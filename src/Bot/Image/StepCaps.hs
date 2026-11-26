{-|
Module      : Bot.Image.StepCaps
Description : Per-primitive resource caps + the wrappers that apply them.

              Each *primitive* image op enforces its own 2 s + 2 GB cap via
              'primitive' (which delegates to 'runStepOp'). *Compounds* —
              orchestrators like @gif@ that compose primitives — go
              through 'compound' (a no-op pass-through). The pipeline
              runner doesn't add any wrap of its own; it just calls each
              op, and the cap-or-no-cap behaviour rides on the op itself.

              This means a 9-frame @gmagik@ ends up with each magik
              invocation running under its own fresh 2 GB cap — exactly
              "rolling 2 GB per frame" — while the gif's own
              palettization / list bookkeeping shares no budget with the
              primitive calls.

              The 30 s overall-pipeline cap still applies to the whole
              run, set in 'Bot.Image.Pipeline'.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Bot.Image.StepCaps
  ( perStepMicros
  , perStepBytes
  , overallMicros
  , runStepOp
  , primitive
  , compound
  ) where

import Codec.Picture (imageData)
import qualified Control.Exception as E
import qualified Data.ByteString as B
import qualified Data.Text as T
import Data.Int (Int64)
import Control.Monad (void)
import System.Timeout (timeout)
import GHC.Conc (setAllocationCounter, enableAllocationLimit, disableAllocationLimit)

import Bot.Image.Types (OpResult(..), ImageOp)

-- | Per-primitive wall-clock cap. Each primitive op invocation has at
--   most this much wall time before 'timeout' kills it and the op result
--   collapses to 'OpNone'.
perStepMicros :: Int
perStepMicros = 2 * 1000 * 1000

-- | Per-primitive allocation budget — cumulative bytes a single primitive
--   invocation may allocate before 'AllocationLimitExceeded' fires.
--   2 GiB comfortably covers a 256×256 magik (~600 MB cumulative). The
--   process heap cap in run.sh (@-M10G@) is the next layer up; the
--   overall-pipeline 30 s cap below is the third.
perStepBytes :: Int64
perStepBytes = 2 * 1024 * 1024 * 1024

-- | Overall pipeline cap. The whole pipeline (decode → ops → encode) has
--   this long wall-clock total; backstop against pathologically deep
--   compounds. Lives here so it's next to the per-step caps.
overallMicros :: Int
overallMicros = 30 * 1000 * 1000

-- | Run an 'IO OpResult' action under the per-primitive time +
--   allocation caps. Any failure (timeout, 'AllocationLimitExceeded', any
--   thrown exception) collapses to 'OpNone'. The result is force-
--   evaluated inside the bracket so allocation lands under the cap.
runStepOp :: IO OpResult -> IO OpResult
runStepOp action = do
  r <- E.try $ timeout perStepMicros $
    E.bracket_
      (do setAllocationCounter perStepBytes
          enableAllocationLimit)
      disableAllocationLimit
      (do res <- action
          forceOpResult res
          return res)
  case r :: Either E.SomeException (Maybe OpResult) of
    Right (Just res) -> return res
    _                -> return OpNone

-- | Force an OpResult deeply enough that allocation lands inside the
--   step bracket. Storable vectors are populated as soon as they exist,
--   so WHNF on 'imageData' is sufficient for images.
forceOpResult :: OpResult -> IO ()
forceOpResult OpNone        = return ()
forceOpResult (OpText t)    = void (E.evaluate (T.length t))
forceOpResult (OpGif bs)    = void (E.evaluate (B.length bs))
forceOpResult (OpImage img) = void (E.evaluate (imageData img))

-- | Wrap a primitive op with the per-step cap. Every primitive entry in
--   the dispatcher goes through this so calling the resulting ImageOp
--   carries its budget with it.
primitive :: ImageOp -> ImageOp
primitive op img = runStepOp (op img)

-- | Pass-through for compounds. Compounds (e.g. 'gif') orchestrate
--   primitive calls; their *own* allocation isn't capped — the budget
--   enforcement happens at the primitive call sites inside them.
compound :: ImageOp -> ImageOp
compound = id
