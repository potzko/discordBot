{-|
Module      : Bot.NumberProperties
Description : Detector that scans messages for numbers and reports each number's properties.
              For each detected integer, every registered property runs and the holding
              labels are appended. Add a new property by dropping a file in
              Bot/NumberProperties/ and registering it in `allProperties`.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BlockArguments #-}
module Bot.NumberProperties
  ( numberPropertyAction
  , inverseNumberPropertyAction
  ) where

import Discord.Types
import Control.Monad (void, unless)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import Data.Maybe (mapMaybe)
import Data.Char (isDigit)

import Bot.Types
import Bot.Util (sendMessageSafe)

import Bot.NumberProperties.Types (Property(..))
import qualified Bot.NumberProperties.Prime        as Prime
import qualified Bot.NumberProperties.Happy        as Happy
import qualified Bot.NumberProperties.Perfect      as Perfect
import qualified Bot.NumberProperties.Abundant     as Abundant
import qualified Bot.NumberProperties.Narcissistic as Narcissistic
import qualified Bot.NumberProperties.Fibonacci    as Fibonacci
import qualified Bot.NumberProperties.Triangular   as Triangular

-- | All registered properties, in the order they appear in replies.
allProperties :: [Property]
allProperties =
  [ Prime.property
  , Happy.property
  , Perfect.property
  , Abundant.property
  , Narcissistic.property
  , Fibonacci.property
  , Triangular.property
  ]

-- | Labels of every property that holds for n. Properties whose
--   `propertyApplies` returns False on n are silently skipped — that's how
--   we keep slow checks (Perfect/Abundant for huge n) from starving the
--   fast ones (Prime/Happy). Properties may return their own custom label
--   (e.g. Fibonacci returns `fibonacci(123)` instead of `fibonacci`).
labelsFor :: Integer -> [T.Text]
labelsFor n =
  [ label
  | p <- allProperties
  , propertyApplies p n
  , Just label <- [propertyLabel p n]
  ]

-- | Names of properties that were actually TESTED on n (propertyApplies
--   passed) but did not hold. Untested properties — the ones a guard
--   skipped because the check would be too slow on a huge n — are
--   omitted; saying a number "doesn't have" a property we never tested
--   would be a lie. The label is the property's plain name (no special
--   formatting like 'fibonacci(123)', since by definition the special
--   form is only produced when the property holds).
invLabelsFor :: Integer -> [T.Text]
invLabelsFor n =
  [ propertyName p
  | p <- allProperties
  , propertyApplies p n
  , Nothing <- [propertyLabel p n]
  ]

-- | Extract bare integers (>= 2) from a message.
extractNumbers :: T.Text -> [Integer]
extractNumbers =
  filter (>= 2)
    . mapMaybe (either (const Nothing) (Just . fst) . TR.decimal)
    . T.words

hasDigit :: T.Text -> Bool
hasDigit = T.any isDigit

numberPropertyAction :: BotAction GlobalState
numberPropertyAction = BotAction
  { botActionName = "NumberProperties"
  , matchMsg = onText (\_ msg ->
      hasDigit msg && any (not . null . labelsFor) (extractNumbers msg))
  , runAction = \event _ -> case event of
      MessageCreate msg -> unless (userIsBot (messageAuthor msg)) do
        let nums = extractNumbers (messageContent msg)
            hits = [(n, ls) | n <- nums, let ls = labelsFor n, not (null ls)]
        case hits of
          [] -> return ()
          _  -> void $ sendMessageSafe "NumberProperties" (messageChannelId msg)
                         (T.unlines (map formatHit hits))
      _ -> return ()
  , actionMemBudget = Nothing
  }

formatHit :: (Integer, [T.Text]) -> T.Text
formatHit (n, props) = T.pack (show n) <> ": " <> T.intercalate ", " props

-- | Inverse-side formatter: phrases the line as "N is not: …" so the
--   output is unambiguous against the positive detector's "N: …".
formatInvHit :: (Integer, [T.Text]) -> T.Text
formatInvHit (n, props) = T.pack (show n) <> " is not: " <> T.intercalate ", " props

-- | Explicit-command sibling of 'numberPropertyAction'. Triggered by a
--   message that starts with "notprops" (case-insensitive); reports,
--   for each integer in the rest of the message, the registered
--   properties that the number does NOT have (only counting properties
--   that were actually tested — see 'invLabelsFor').
--
--   We don't auto-trigger this on every numeric message the way the
--   positive detector does: almost every number lacks most properties,
--   so an auto-trigger would fire on essentially every numeric line and
--   drown the channel.
inverseNumberPropertyAction :: BotAction GlobalState
inverseNumberPropertyAction = BotAction
  { botActionName = "InverseNumProperties"
  , matchMsg = onText (\_ txt -> "notprops" `T.isPrefixOf` T.toLower (T.stripStart txt))
  , runAction = \event _ -> case event of
      MessageCreate msg -> unless (userIsBot (messageAuthor msg)) do
        let body = T.strip (T.dropWhile (/= ' ') (messageContent msg))
            nums = extractNumbers body
            hits = [(n, ls) | n <- nums, let ls = invLabelsFor n, not (null ls)]
        case hits of
          [] -> return ()
          _  -> void $ sendMessageSafe "InverseNumProperties" (messageChannelId msg)
                         (T.unlines (map formatInvHit hits))
      _ -> return ()
  , actionMemBudget = Nothing
  }
