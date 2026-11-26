{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE GADTs #-}

module Main (main) where

import Discord
import Discord.Types
import Discord.Requests (ChannelRequest(CreateMessage))
import Control.Monad (unless, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (ask, runReaderT)
import qualified Control.Exception as E
import qualified Data.Text.IO as TIO
import qualified Data.Text as T
import Data.Int (Int64)
import System.Environment (getEnv)
import System.Timeout (timeout)
import Configuration.Dotenv (loadFile, defaultConfig)
import GHC.Conc (setAllocationCounter, enableAllocationLimit, disableAllocationLimit)

import Bot.Types (GlobalState(..), BotAction(..))
import Bot.PingPong (pingAction, pongAction)
import Bot.Dice (diceAction)
import Bot.MathExpr (calcAction)
import Bot.FactorialDetector (factorialAction)
import Bot.PolinomeAction (polinoeAction, seriesAction)
import Bot.FibAction (fibAction)
import Bot.RebaseAction (rebaseAction)
import Bot.HelpAction (helpAction, mathHelpAction)
import Bot.Collatz (collatzAction)
import Bot.Choose (chooseAction, coinflipAction)
import Bot.Factorize (factorizeAction)
import Bot.Pi (piAction)
import Bot.E (eAction)
import Bot.PalindromeDetector (palindromeAction)
import Bot.ExcludedMiddleDetector (excludedMiddleAction)
import Bot.NumberProperties (numberPropertyAction, inverseNumberPropertyAction)
import Bot.ImageDetector (imageDetectorAction)
import Bot.Image.Worker (newImageWorker, startWorkerThread)
import Bot.Image.ChannelCache (ImageCache, CachedImage(..), newImageCache, pushIfTracked)
import Bot.Image.SourceResolver (isImageAttachment)
import Bot.Image.SavedPipelines (newSavedPipelines)
import Bot.Image.Presets (botPresets)

-- | Per-action wall-clock cap (5 seconds).
actionTimeoutMicros :: Int
actionTimeoutMicros = 5 * 1000000

-- | Default per-action allocation budget (100 MB). Individual actions can
--   override via `actionMemBudget` on their `BotAction` (e.g. Factorize asks
--   for 500 MB).
defaultMemBudget :: Int64
defaultMemBudget = 100 * 1024 * 1024

data ActionOutcome = Ok | TimedOut | OutOfMemory

-- | Handles incoming Discord events; runs the first matching action under
--   both a wall-clock and an allocation cap.
handleEvent :: ImageCache -> [BotAction GlobalState] -> GlobalState -> Event -> DiscordHandler ()
handleEvent cache actions state ev@(MessageCreate msg) = do
  let chan = messageChannelId msg
  unless (userIsBot (messageAuthor msg)) $ do
    -- Live cache update: if this message has image attachments AND its
    -- channel is already tracked, push the URLs to the front of the ring.
    -- We never auto-initialise from the event stream (that's deferred to
    -- the first pipeline command in a channel).
    liftIO $ mapM_ (pushIfTracked cache chan . CachedUrl . attachmentUrl)
                   (filter isImageAttachment (messageAttachments msg))
    handleActions actions chan
  where
    handleActions [] _ = return ()
    handleActions (b@BotAction{..}:rest) chan =
      if matchMsg state msg
        then runWithBounds b chan (runAction ev state)
        else handleActions rest chan
handleEvent _ _ _ _ = return ()

-- | Run a handler under both a wall-clock timeout and a per-thread allocation
--   limit. The allocation budget comes from the action's own `actionMemBudget`
--   (falling back to the global default).
runWithBounds :: BotAction GlobalState -> ChannelId -> DiscordHandler () -> DiscordHandler ()
runWithBounds botAction chan handler = do
  env <- ask
  outcome <- liftIO $ do
    let budget = maybe defaultMemBudget id (actionMemBudget botAction)
    setAllocationCounter budget
    enableAllocationLimit
    result <- E.try (timeout actionTimeoutMicros (runReaderT handler env))
                `E.finally` disableAllocationLimit
    return $ case result of
      Right (Just _) -> Ok
      Right Nothing  -> TimedOut
      Left (_ :: E.AllocationLimitExceeded) -> OutOfMemory
  case outcome of
    Ok          -> return ()
    TimedOut    -> void $ restCall $ CreateMessage chan "That took too long."
    OutOfMemory -> void $ restCall $ CreateMessage chan "That used too much memory."

-- | Entry point of the Discord bot
main :: IO ()
main = do
  loadFile defaultConfig
  token <- getEnv "DISCORD_TOKEN"
  -- Image pipeline: a per-channel image cache (lazy, populated on first
  -- use), the worker that drains the job queue, and the named-pipeline
  -- registry (loaded from disk). The worker thread is started in
  -- discordOnStart once we have a DiscordHandle.
  imageCache  <- newImageCache
  imageWorker <- newImageWorker imageCache
  imagePipes  <- newSavedPipelines botPresets
  let globalState = GlobalState
      actions =
        [ mathHelpAction      -- before helpAction so "help -- math" wins
        , helpAction
        -- explicit commands
        , pingAction
        , pongAction
        , diceAction
        , calcAction
        , polinoeAction
        , seriesAction
        , fibAction
        , rebaseAction
        , collatzAction
        , factorizeAction
        , piAction
        , eAction
        , chooseAction
        , coinflipAction
        -- image pipeline. Explicit command (`img <pipeline>`), must be
        -- ordered BEFORE the detectors — otherwise numberPropertyAction or
        -- factorialAction will eat messages like "img stretch 12 100" first.
        , imageDetectorAction imageWorker imagePipes
        -- explicit number-properties command (`notprops <n...>`) — placed
        -- ahead of the auto-trigger detectors so its specific prefix wins
        -- before factorialAction / palindromeAction / numberPropertyAction
        -- get a chance to fire on a message like "notprops 11".
        , inverseNumberPropertyAction
        -- text-based detectors
        , factorialAction
        , palindromeAction
        , excludedMiddleAction
        -- number-based detectors
        , numberPropertyAction
        ]
  err <- runDiscord $ def
    { discordToken = T.pack token
    , discordOnStart = do
        handle <- ask
        liftIO $ startWorkerThread imageWorker handle
        liftIO $ putStrLn "Bot started"
    , discordOnEvent = handleEvent imageCache actions globalState
    }
  TIO.putStrLn err
