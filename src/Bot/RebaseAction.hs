-- The `rebase` command: rewrites a number from one base into another, where a
-- base may be negative or a fraction. `rebaseReply` turns the message into the
-- reply text and `rebaseAction` sends it.
{-# LANGUAGE OverloadedStrings #-}
module Bot.RebaseAction (rebaseAction, rebaseReply) where

import Discord.Types
import Control.Monad (foldM, void, unless)
import Data.List (elemIndex, unfoldr)
import Data.Ratio ((%), numerator, denominator)
import qualified Data.Text as T
import Text.Read (readMaybe)
import Bot.Types
import Bot.Util (sendMessageSafe)

base64Digits :: String
base64Digits = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz+/"

-- A base as typed, `a` or `a/b`, as the pair (a, b).
parseBase :: String -> Maybe (Integer, Integer)
parseBase str = case break (== '/') str of
  (top, "") -> (\a -> (a, 1)) <$> readMaybe top
  (top, _ : bottom) -> (,) <$> readMaybe top <*> readMaybe bottom

-- In lowest terms a/b the digits run from 0 to |a| - 1, and every whole number
-- has a finite representation when |a| > |b|. Base 1 is unary.
validBase :: (Integer, Integer) -> Maybe Rational
validBase (_, 0) = Nothing
validBase (a, b)
  | base == 1 = Just base
  | size > denominator base && size <= 64 = Just base
  | otherwise = Nothing
  where
    base = a % b
    size = abs (numerator base)

-- The value of a digit string, which may carry a leading minus.
parseDigits :: String -> Rational -> Maybe Rational
parseDigits ('-' : digits@(first : _)) base
  | first /= '-' = negate <$> parseDigits digits base
parseDigits digits 1
  | all (== '1') digits = Just (fromIntegral (length digits))
  | otherwise = Nothing
parseDigits digits base = foldM push 0 digits
  where
    push value c = case elemIndex c base64Digits of
      Just d | toInteger d < abs (numerator base) ->
        Just (value * base + fromIntegral d)
      _ -> Nothing

-- Positive bases need a minus sign for negative numbers, negative bases do not.
-- Each digit is the remainder modulo a, and what is left is divided by a/b.
toBase :: Integer -> Rational -> String
toBase 0 _ = "0"
toBase n base
  | n < 0 && base > 0 = '-' : toBase (negate n) base
  | base == 1 = replicate (fromInteger n) '1'
  | otherwise = reverse (unfoldr digit n)
  where
    a = numerator base
    digit 0 = Nothing
    digit left =
      let d = left `mod` abs a
      in Just ( base64Digits !! fromInteger d
              , (left - d) `div` a * denominator base )

showRatio :: Rational -> T.Text
showRatio r
  | denominator r == 1 = tshow (numerator r)
  | otherwise = tshow (numerator r) <> "/" <> tshow (denominator r)

-- Replies to a message such as "rebase 1100 2 10".
rebaseReply :: T.Text -> T.Text
rebaseReply message = case words (T.unpack message) of
  ("rebase" : digits : from : to : _)
    | Just fromTyped <- parseBase from, Just toTyped <- parseBase to ->
        case (validBase fromTyped, validBase toTyped) of
          (Just fromBase, Just toBaseValid) ->
            convert digits fromBase toBaseValid
          _ -> "A base is a whole number or a fraction a/b with |a| > |b|, "
                 <> "|a| at most 64, or 1."
  _ -> "Usage: `rebase <number> <fromBase> <toBase>`"

convert :: String -> Rational -> Rational -> T.Text
convert digits from to = case parseDigits digits from of
  Nothing -> "Invalid digits for source base."
  Just value
    | denominator value /= 1 ->
        source <> " is " <> showRatio value
          <> ", only whole numbers can be rewritten."
    | otherwise ->
        source <> " = " <> quoted (toBase (numerator value) to) to
  where
    source = quoted digits from
    quoted number base =
      "`" <> T.pack number <> "` (base " <> showRatio base <> ")"

-- Discord command
rebaseAction :: BotAction GlobalState
rebaseAction = BotAction
  { botActionName = "RebaseAction"
  , matchMsg = onText (\_ msg -> "rebase" `T.isPrefixOf` T.toLower msg)
  , runAction = \event _ -> case event of
      MessageCreate msg -> unless (userIsBot (messageAuthor msg)) $
        void $ sendMessageSafe "RebaseAction" (messageChannelId msg)
          (rebaseReply (messageContent msg))
      _ -> return ()
  , actionMemBudget = Nothing
  }

tshow :: Show a => a -> T.Text
tshow = T.pack . show
