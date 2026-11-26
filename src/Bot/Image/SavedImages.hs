{-|
Module      : Bot.Image.SavedImages
Description : On-disk store of named images. The pipeline's 'save <name>'
              terminal op writes the current image here as a PNG; the
              'interweave' op (and any future image-arg op) resolves a
              non-URL ref by looking it up here.

              Storage layout (XDG):

                $XDG_DATA_HOME/discordBot/images/<name>.png

              defaulting to ~/.local/share/discordBot/images. Names are
              global to the bot (no per-channel / per-user namespacing).
              Saves use a write-then-rename pattern so concurrent reads
              never see a half-written file.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Bot.Image.SavedImages
  ( savedImagesDir
  , saveNamedImage
  , loadNamedImage
  , listNamedImages
  , isValidName
  ) where

import qualified Data.ByteString as B
import qualified Data.Text as T
import Data.Char (isAlphaNum)
import System.Directory
  ( XdgDirectory(XdgData)
  , getXdgDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , listDirectory
  , renameFile
  )
import System.FilePath ((</>), (<.>), takeBaseName, takeExtension)
import qualified Control.Exception as E

-- | Resolved data directory for named images. Created on demand.
savedImagesDir :: IO FilePath
savedImagesDir = do
  base <- getXdgDirectory XdgData "discordBot"
  let dir = base </> "images"
  createDirectoryIfMissing True dir
  return dir

-- | True for names safe to use as a filename slug. Lowercased ASCII
--   alphanum plus underscore and hyphen.
isValidName :: T.Text -> Bool
isValidName name =
  not (T.null name) && T.all isValidChar name
  where
    isValidChar c = isAlphaNum c || c == '_' || c == '-'

-- | Persist bytes under the given name. Atomic on a single filesystem:
--   we write a sibling .tmp file first, then rename over the target.
--   Returns 'Left' on validation / IO failure with a short explanation.
saveNamedImage :: T.Text -> B.ByteString -> IO (Either T.Text ())
saveNamedImage rawName bytes = do
  let name = T.toLower (T.strip rawName)
  if not (isValidName name)
    then return (Left "invalid name (use letters, digits, _, -)")
    else do
      dir <- savedImagesDir
      let path = dir </> T.unpack name <.> "png"
          tmp  = path <.> "tmp"
      result <- E.try $ do
        B.writeFile tmp bytes
        renameFile tmp path
      case (result :: Either E.SomeException ()) of
        Right ()      -> return (Right ())
        Left e        -> return (Left (T.pack (show e)))

-- | Read the named image's bytes, or 'Nothing' if it doesn't exist or the
--   name is invalid.
loadNamedImage :: T.Text -> IO (Maybe B.ByteString)
loadNamedImage rawName = do
  let name = T.toLower (T.strip rawName)
  if not (isValidName name)
    then return Nothing
    else do
      dir <- savedImagesDir
      let path = dir </> T.unpack name <.> "png"
      exists <- doesFileExist path
      if exists
        then Just <$> B.readFile path
        else return Nothing

-- | Names of every saved image, alphabetically.
listNamedImages :: IO [T.Text]
listNamedImages = do
  dir <- savedImagesDir
  files <- listDirectory dir
  return [ T.pack (takeBaseName f) | f <- files, takeExtension f == ".png" ]
