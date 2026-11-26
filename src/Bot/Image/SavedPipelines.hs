{-|
Module      : Bot.Image.SavedPipelines
Description : Two-tier registry of named pipelines.

                * **presets** — pipelines baked into the bot source. Loaded
                  once at startup from 'Bot.Image.Presets', immutable at
                  runtime, survive 'img clean'.
                * **user**    — pipelines defined at runtime via
                  @img define@. Persisted to disk so they survive a bot
                  restart, removable individually via @img undefine@, and
                  wipeable in one go via @img clean@.

              On lookup, user entries shadow presets so a user can override
              a preset locally; @img clean@ then restores the preset by
              removing the user override. Storage for user entries is a
              single JSON file at $XDG_DATA_HOME/discordBot/pipelines.json
              with schema {"version": 1, "pipelines": {"name": "body"}}.
              Bodies are stored *already flattened*: when you define one
              that references another, the referenced expansion is inlined
              at define time. Subsequent edits to the inner one don't
              ripple outward, and runtime expansion never needs to recurse.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Bot.Image.SavedPipelines
  ( -- * Handle
    SavedPipelines
  , PipelineOrigin(..)
  , newSavedPipelines
    -- * Queries
  , lookupPipeline
  , lookupPipelineOrigin
  , listPipelines
    -- * Mutations
  , definePipeline
  , undefinePipeline
  , clearUserPipelines
    -- * Pipeline expansion
  , expandPipelineText
  ) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Data.Aeson (FromJSON(..), ToJSON(..), decode, encode, object, withObject, (.=), (.:?), (.!=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Text as T

import System.Directory
  ( XdgDirectory(XdgData)
  , getXdgDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , renameFile
  )
import System.FilePath ((</>), (<.>))

-- | Where a stored pipeline came from. Used by 'listPipelines' so the bot
--   can group output (and by callers that need to render different UI for
--   the two tiers).
data PipelineOrigin
  = PresetPipeline   -- ^ baked into the bot source; immutable at runtime
  | UserPipeline     -- ^ added at runtime via 'definePipeline'
  deriving (Eq, Show)

-- | Handle to the in-memory user cache + immutable presets + on-disk path
--   for the user store. The TVar is the source of truth for reads on the
--   user side; every define/undefine flushes to disk before returning.
data SavedPipelines = SavedPipelines
  { spUser    :: !(TVar (M.Map T.Text T.Text))
  , spFile    :: !FilePath
  , spPresets :: !(M.Map T.Text T.Text)
  }

-- | $XDG_DATA_HOME/discordBot/pipelines.json (creating the parent dir if
--   needed). Independent of 'Bot.Image.SavedImages' so deleting the image
--   store doesn't cost you your named pipelines.
savedPipelinesFile :: IO FilePath
savedPipelinesFile = do
  base <- getXdgDirectory XdgData "discordBot"
  createDirectoryIfMissing True base
  return (base </> "pipelines.json")

-- | On-disk schema. version is preserved so we can do non-breaking
--   migrations later (rename fields, add metadata) without invalidating
--   existing user data.
data PipelinesFile = PipelinesFile
  { pfVersion :: !Int
  , pfPipes   :: !(M.Map T.Text T.Text)
  } deriving (Show)

instance FromJSON PipelinesFile where
  parseJSON = withObject "PipelinesFile" $ \o -> do
    v <- o .:? "version"   .!= 1
    p <- o .:? "pipelines" .!= M.empty
    return (PipelinesFile v p)

instance ToJSON PipelinesFile where
  toJSON (PipelinesFile v p) =
    object [ "version" .= v, "pipelines" .= p ]

-- | Allocate a registry with the given preset map. User pipelines are
--   loaded from disk; a missing / unparseable file silently starts empty.
--   We never crash the bot over a corrupt store.
newSavedPipelines :: M.Map T.Text T.Text -> IO SavedPipelines
newSavedPipelines presets = do
  path <- savedPipelinesFile
  m    <- loadFromDisk path
  tv   <- atomically (newTVar m)
  return (SavedPipelines tv path presets)

loadFromDisk :: FilePath -> IO (M.Map T.Text T.Text)
loadFromDisk path = do
  exists <- doesFileExist path
  if not exists
    then return M.empty
    else do
      result <- E.try (BL.readFile path)
      case (result :: Either E.SomeException BL.ByteString) of
        Left  _  -> return M.empty
        Right bs -> case decode bs :: Maybe PipelinesFile of
          Just pf -> return (pfPipes pf)
          Nothing -> return M.empty

-- | Atomic snapshot of the user map to disk: encode current state, write
--   to a sibling .tmp, rename over the target. Presets are baked into the
--   binary and never touched here.
flushToDisk :: SavedPipelines -> IO (Either T.Text ())
flushToDisk sp = do
  m <- atomically (readTVar (spUser sp))
  let payload = encode (PipelinesFile 1 m)
      tmp     = spFile sp <.> "tmp"
  result <- E.try $ do
    BL.writeFile tmp payload
    renameFile  tmp (spFile sp)
  return $ case (result :: Either E.SomeException ()) of
    Right () -> Right ()
    Left  e  -> Left  (T.pack (show e))

-- | User-then-preset lookup. A user pipeline with the same name shadows
--   the corresponding preset; after @img clean@ the preset surfaces again.
lookupPipeline :: SavedPipelines -> T.Text -> IO (Maybe T.Text)
lookupPipeline sp name = fmap (fmap fst) (lookupPipelineOrigin sp name)

-- | Like 'lookupPipeline' but also tells you which tier you got the body
--   from. Useful when the bot wants to mark a preset specially in UI.
lookupPipelineOrigin :: SavedPipelines -> T.Text -> IO (Maybe (T.Text, PipelineOrigin))
lookupPipelineOrigin sp name = do
  u <- atomically (readTVar (spUser sp))
  case M.lookup name u of
    Just b  -> return (Just (b, UserPipeline))
    Nothing -> case M.lookup name (spPresets sp) of
      Just b  -> return (Just (b, PresetPipeline))
      Nothing -> return Nothing

-- | Every pipeline with its tier, alphabetical. If a user has overridden a
--   preset (same name in both maps), we report it ONCE with origin
--   'UserPipeline' since that's what's actually being used.
listPipelines :: SavedPipelines -> IO [(T.Text, T.Text, PipelineOrigin)]
listPipelines sp = do
  u <- atomically (readTVar (spUser sp))
  let presetOnly = M.difference (spPresets sp) u
      userRows   = [(n, b, UserPipeline)   | (n, b) <- M.toAscList u]
      presetRows = [(n, b, PresetPipeline) | (n, b) <- M.toAscList presetOnly]
  return (userRows ++ presetRows)

-- | Install (or overwrite) a user pipeline. The body is stored verbatim —
--   the caller is responsible for having expanded any references before
--   handing them in (otherwise re-edits of inner pipelines would ripple
--   outward in surprising ways).
definePipeline :: SavedPipelines -> T.Text -> T.Text -> IO (Either T.Text ())
definePipeline sp name body = do
  atomically $ modifyTVar' (spUser sp) (M.insert name body)
  flushToDisk sp

-- | Remove a user pipeline. Returns True iff a USER entry was removed; a
--   matching preset name doesn't count (presets are immutable, and a user
--   asking to undefine a preset gets a "no such pipeline" reply).
undefinePipeline :: SavedPipelines -> T.Text -> IO Bool
undefinePipeline sp name = do
  existed <- atomically $ do
    m <- readTVar (spUser sp)
    if M.member name m
      then do
        writeTVar (spUser sp) (M.delete name m)
        return True
      else return False
  if existed
    then flushToDisk sp >> return True
    else return False

-- | Wipe all USER pipelines in one go. Presets are untouched; bodies that
--   were shadowed by user overrides re-surface. Used by @img clean@ for
--   development resets.
clearUserPipelines :: SavedPipelines -> IO ()
clearUserPipelines sp = do
  atomically $ writeTVar (spUser sp) M.empty
  _ <- flushToDisk sp
  return ()

-- | Substitute every bare-name reference in 'text' with its stored
--   expansion (checking user first, then presets). Stored expansions are
--   already flattened, so a single pass is enough — we never recurse.
--
--   A "bare-name reference" is a pipeline segment (between '|') consisting
--   of a single token with no positional args. Segments with args are
--   left alone (they must be primitive op invocations like @stretch 0
--   200@). The pipeline parser will produce a useful error later if the
--   leftover name still isn't a primitive.
expandPipelineText :: SavedPipelines -> T.Text -> IO T.Text
expandPipelineText sp text = do
  let segments = T.splitOn "|" text
  expanded <- mapM (expandSegment sp) segments
  return (T.intercalate "|" expanded)

expandSegment :: SavedPipelines -> T.Text -> IO T.Text
expandSegment sp seg =
  case T.words (T.strip seg) of
    [singleToken] -> do
      mBody <- lookupPipeline sp (T.toLower singleToken)
      case mBody of
        Just body -> return body
        Nothing   -> return seg
    _ -> return seg
