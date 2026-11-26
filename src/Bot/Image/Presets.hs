{-|
Module      : Bot.Image.Presets
Description : Bot-defined named pipelines that ship with the binary. These
              survive @img clean@ and can be shadowed (but not removed) by
              user pipelines of the same name.

              To add a preset, append to 'botPresets'. The body must be
              composed of primitive ops and/or other earlier presets;
              everything is flattened to primitives at startup so runtime
              lookup never has to chase references.
-}

{-# LANGUAGE OverloadedStrings #-}
module Bot.Image.Presets (botPresets) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T

-- | The full preset table. Order doesn't matter for lookup; alphabetical
--   here just to make diffs readable.
botPresets :: M.Map T.Text T.Text
botPresets = M.fromList
  [ ( "thicc"
    , "stretch 0 200 | stretch 1 150"
    )
    -- 'gmagik' lives in 'Bot.Image.Ops' now (a real compound op rather
    -- than a string-expansion preset) so it can carry its own frame
    -- count + per-frame delay.
  ]
