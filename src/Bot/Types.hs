{-# LANGUAGE OverloadedStrings #-}
module Bot.Types
  ( GlobalState(..)
  , BotAction(..)
  , MessagePredicate
  , MessageAction
  , onText
  ) where

import Discord
import Discord.Types
import Data.Int (Int64)
import qualified Data.Text as T

-- | A match predicate now sees the whole Message (so detectors that care
--   about attachments, embeds, etc. can dispatch in one place). Existing
--   text-only matchers can lift their predicate with 'onText'.
type MessagePredicate state = state -> Message -> Bool
type MessageAction state = Event -> state -> DiscordHandler ()

-- | Lift a Text-based predicate to a Message-based one by looking at
--   'messageContent'. Most existing commands wrap themselves with this.
onText :: (state -> T.Text -> Bool) -> MessagePredicate state
onText p st m = p st (messageContent m)

data BotAction state = BotAction
  { botActionName   :: String
  , matchMsg        :: MessagePredicate state
  , runAction       :: MessageAction state
  -- | Per-action allocation budget override. Nothing means "use the global
  --   default in Main." Set this when an action legitimately needs more
  --   headroom than the default (e.g. Factorize).
  , actionMemBudget :: Maybe Int64
  }

data GlobalState = GlobalState
