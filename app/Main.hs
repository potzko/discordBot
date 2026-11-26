{-|
Module      : Main (image-pipe-test)
Description : Discord-free CLI harness for the image pipeline. Lets you run
              the same pipeline core the bot uses against any local image:

                stack exec image-pipe-test -- "<pipeline-text>" in.png out.png

              Accepts the same op syntax as the bot: '|'-separated op
              segments, each a name plus positional args. Terminal ops
              (checksum/dims/bytes) print their text result to stdout.
-}

{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (exitFailure)

import Bot.Image.Pipeline
import Bot.Image.SavedPipelines (newSavedPipelines, expandPipelineText)
import Bot.Image.Presets (botPresets)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [pipelineText, inPath, outPath] -> runOne pipelineText inPath outPath
    _ -> do
      putStrLn "usage: image-pipe-test <pipeline-text> <input-path> <output-path>"
      putStrLn "  pipeline-text is '|'-separated ops; \"\" is the identity pipeline."
      putStrLn "  Defined names from $XDG_DATA_HOME/discordBot/pipelines.json are"
      putStrLn "  expanded before parsing (same store the bot uses)."
      exitFailure

runOne :: String -> FilePath -> FilePath -> IO ()
runOne pipelineText inPath outPath = do
  savedPipes <- newSavedPipelines botPresets
  expanded   <- expandPipelineText savedPipes (T.pack pipelineText)
  ops <- case resolvePipelineText expanded of
    Right xs  -> return xs
    Left err  -> do
      TIO.putStrLn ("pipeline parse error: " <> err)
      exitFailure
  bytes <- BL.readFile inPath
  result <- runPipelineOnBytes ops bytes
  case result of
    PipelineImage png -> do
      B.writeFile outPath png
      putStrLn ("wrote " <> outPath <> " (" <> show (B.length png) <> " bytes, PNG)")
    PipelineGif gif -> do
      B.writeFile outPath gif
      putStrLn ("wrote " <> outPath <> " (" <> show (B.length gif) <> " bytes, GIF)")
    PipelineText t ->
      -- Terminal ops (checksum/dims/bytes) and op-level error messages both
      -- come through here. Either way it's a successful pipeline run that
      -- happened to produce text instead of an image.
      TIO.putStrLn t
    PipelineDownloadFailed -> do
      putStrLn "download failed (shouldn't happen for file input)"
      exitFailure
    PipelineFailed -> do
      putStrLn "pipeline failed (alloc cap / timeout / decode / OpNone)"
      exitFailure
