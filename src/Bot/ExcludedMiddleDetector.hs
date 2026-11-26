{-|
Module      : Bot.ExcludedMiddleDetector
Description : Detects litotes-y hedging language ("not like I like this", "I prefer
              not to go there", "I think not") and fires back with a law-of-excluded-
              middle shitpost. The joke: these idioms use "not X" as a stand-in for
              "the opposite of X", which only works if you assume there's no middle
              ground between them.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BlockArguments #-}
module Bot.ExcludedMiddleDetector (excludedMiddleAction) where

import Discord.Types
import Control.Monad (void, unless, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Data.Char (toLower)
import System.Random (randomRIO)
import Text.Regex.TDFA ((=~))
import Bot.Types
import Bot.Util (sendMessageSafe)

-- | Lowercase and collapse whitespace runs to single spaces, so multi-word
--   trigger patterns match regardless of newlines/extra spacing in the source.
normalize :: T.Text -> T.Text
normalize = T.unwords . T.words . T.map toLower

-- | Negation idioms that (mis)use "not X" as a stand-in for "the opposite of
--   X" — only sound if you assume the law of excluded middle. Matched as
--   POSIX ERE against the normalized (lowercased) message, so alternations
--   cover common inflections without hand-listing every variant.
patterns :: [String]
patterns =
  [ "not (really |especially |exactly )?like i" -- "not like I like this", "not really like I care"
  , "not (really |especially |exactly )?that i" -- "not that I mind"
  , "prefers? not to"                           -- "I'd prefer not to go there"
  , "i (would |might )?think not"
  , "not un[a-z]+"                              -- classic litotes: "not unhappy", "not uncommon"
  , "not not"                                   -- direct double negative: "not not going"
  , "not (the )?worst"                          -- "well, that's not the worst"
  , "not (the )?biggest fan"                    -- "not the biggest fan of this"
  , "can'?t say i"                              -- "can't say I disagree"
  , "wouldn'?t say"                             -- "wouldn't say no"
  , "i don'?t dislike"
  , "not wrong"                                 -- "that's not wrong" — on-theme hedge
  ]

isExcludedMiddle :: T.Text -> Bool
isExcludedMiddle txt = any (normalized =~) patterns
  where normalized = normalize txt

retorts :: [T.Text]
retorts =
  [ "We assume the law of excluded middle not because it's right, but because it's not wrong. :D"
  , "Tertium non datur."
  , "L + ratio + not P + didn't even consider a potential option"
  , "Somewhere, a constructivist logician just felt a disturbance in the force."
  ]

-- | Pick a uniformly random element. Caller must ensure the list is non-empty.
pickRandom :: [a] -> IO a
pickRandom [] = error "pickRandom: empty list"
pickRandom xs = do
  i <- randomRIO (0, length xs - 1)
  return (xs !! i)

excludedMiddleAction :: BotAction GlobalState
excludedMiddleAction = BotAction
  { botActionName = "ExcludedMiddleDetector"
  , matchMsg = onText (\_ txt -> isExcludedMiddle txt)
  , runAction = \event _ -> case event of
      MessageCreate msg -> unless (userIsBot (messageAuthor msg)) $
        when (isExcludedMiddle (messageContent msg)) $ do
          retort <- liftIO (pickRandom retorts)
          void $ sendMessageSafe "ExcludedMiddleDetector" (messageChannelId msg) retort
      _ -> return ()
  , actionMemBudget = Nothing
  }
