-- The `help` command. `pages` holds the help text, one Discord message each,
-- `helpReply` picks the reply for a message and `helpAction` sends it.
{-# LANGUAGE OverloadedStrings #-}
module Bot.HelpAction (helpAction, helpReply) where

import Discord.Types
import Control.Monad (unless)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import Bot.Util (sendMessageSafe)

import Bot.Types

-- Each page is its title and its lines, numbered from 0 in this order.
pages :: [(T.Text, [T.Text])]
pages =
  [ ("basics: ping, calc, roll, choose, coinflip",
      [ "**ping** / **pong** - Replies `Pong!` / `Ping!`."
      , ""
      , "**calc** - Send an integer expression by itself, with no command word."
      , "  Example: `1 + 2 * (3 + 4)`"
      , "  `+ - * /` (division rounds down), `%` remainder, `**` power."
      , "  Bitwise: `&` and, `|` or, `^` xor, `!` not, `!&` nand, `!|` nor."
      , "  Bitwise not, nand and nor keep 32 bits."
      , ""
      , "**roll** `Label(NdK)` - Rolls N dice with K sides. Groups can be named and"
      , "  nested, and each group shows the total of what is inside."
      , "  Example: `roll attack(2d8 electric(2d6 1d4))`"
      , ""
      , "**choose** `A | B | C` - Picks one option uniformly at random."
      , "  Example: `choose pizza | sushi | tacos`"
      , ""
      , "**coinflip** - Heads or tails."
      ])
  , ("polynomials: solve, aberth",
      [ "A polynomial is a sum of terms in `x`, such as `3x^2 - 2x + 1`. Its roots"
      , "are the x that make it 0, and may be complex, written `a + bi`."
      , ""
      , "**solve** `<polynomial>` - Finds all roots. The word `solve` is optional,"
      , "  and `series` works too."
      , "  Example: `x^3 - 2x - 5`"
      , "  It uses the hyper-Catalan series of Wildberger and Rubine, which counts"
      , "  the ways to cut a polygon into smaller polygons. A few terms give a step"
      , "  toward a root, and each root found is divided out before the next."
      , ""
      , "**aberth** `<polynomial>` - The same with Aberth iteration: one guess per"
      , "  root, all improved together, each pushed away from the others. It runs a"
      , "  fixed number of rounds, so hard polynomials may come out inaccurate."
      , "  Example: `aberth x^2 - 1`"
      , ""
      , "A reply longer than one Discord message is not sent, so keep the degree"
      , "modest."
      ])
  , ("numbers: fib, rebase, collatz, factorize",
      [ "**fib** `N` - The Nth Fibonacci number: 0, 1, 1, 2, 3, 5, 8, ... Negative N"
      , "  works too, F(-n) = (-1)^(n+1) F(n). Fast doubling takes about log2(N)"
      , "  steps."
      , "  Example: `fib 10`"
      , ""
      , "**rebase** `Num From To` - Rewrites a whole number in another base."
      , "  Examples: `rebase 12 10 2` -> `1100`, `rebase 2 10 -2` -> `110`,"
      , "  `rebase 3 10 3/2` -> `20`"
      , "  A base is a whole number or a fraction a/b, and either part may be"
      , "  negative. In lowest terms |a| is above |b| and at most 64, or the base"
      , "  is 1. Digits run 0-9, A-Z, a-z, + and /, stopping below |a|. Negative"
      , "  bases need no minus sign."
      , ""
      , "**collatz** `N` - Halve N if even, else take 3N+1, until reaching 1. Shows"
      , "  the sequence, the number of steps and the peak. Nobody has proven that"
      , "  every N gets there."
      , "  Example: `collatz 27`"
      , ""
      , "**factorize** `N` - Prime factors of N >= 2, also spelled `factorise`."
      , "  Trial division by primes up to 10000, then Miller-Rabin and Pollard"
      , "  rho-Brent. Gives up after 2 seconds."
      , "  Example: `factorize 360` -> `360 = 2^3 * 3^2 * 5`"
      ])
  , ("digits: pi, e",
      [ "**pi** `N` (default 0) - 100 hexadecimal digits of pi from position N."
      , "  Example: `pi 0` -> `3.243F6A8885A308D31319...`"
      , "  The Bailey-Borwein-Plouffe formula reaches position N without computing"
      , "  the digits before it:"
      , "  pi = sum of 16^(-k) (4/(8k+1) - 2/(8k+4) - 1/(8k+5) - 1/(8k+6))."
      , ""
      , "**e** `N` (default 0) - 100 decimal digits of e from position N."
      , "  Example: `e 0` -> `2.71828182845904523536...`"
      , "  Sums 1/k! over k >= 0 by binary splitting, with one big division at the"
      , "  end. No way is known to skip ahead, so every digit up to N is computed."
      , ""
      , "To read either in another base, pass the digits to `rebase`."
      ])
  , ("images: img",
      [ "**img** `<pipeline>` - Applies operations to an image, chained with `|`."
      , "  Example: `img flip | invert | grayscale`"
      , "  The image is the attachment on your message, else the one you replied to,"
      , "  else the most recent image in the channel."
      , ""
      , "**img help** - Every operation, the limits, and how to save your own"
      , "  pipelines (define, undefine, list, show, clean, profile)."
      ])
  , ("detectors: replies without a command",
      [ "These read every message that no command claimed, and only one replies."
      , ""
      , "**Factorial** - A word like `12!` means 12 * 11 * ... * 1. Gives the exact"
      , "  value up to 30 digits, otherwise the digit count by Kamenetsky's formula."
      , ""
      , "**Palindrome** - A whole message that reads the same both ways, ignoring"
      , "  spaces, punctuation and case. Needs 5 or more characters, not all equal."
      , ""
      , "**Excluded middle** - Hedges such as `not wrong` or `I think not` get a"
      , "  logician's reply."
      , ""
      , "**Number properties** - See `help -6`."
      ])
  , ("number properties, notprops",
      [ "For each whole number of at least 2 in a message, the bot lists which of"
      , "these it is. **notprops** `N ...` lists the ones it is not."
      , "  Example: `notprops 11`"
      , ""
      , "- prime: divisible only by 1 and itself (Miller-Rabin, probabilistic for"
      , "  large numbers)."
      , "- happy: summing the squares of its digits, repeatedly, reaches 1."
      , "- perfect: equals the sum of its smaller divisors, 6 = 1 + 2 + 3."
      , "- abundant: its smaller divisors add up to more than it."
      , "- narcissistic: equals the sum of its digits, each raised to the number of"
      , "  digits, 153 = 1^3 + 5^3 + 3^3."
      , "- fibonacci: in the Fibonacci sequence, shown with its position."
      , "- triangular: equals 1 + 2 + ... + k, so 8n + 1 is a square."
      , ""
      , "Perfect and abundant are only checked up to 10^12."
      ])
  ]

index :: T.Text
index = T.intercalate "\n" $
  [ "**Help** is split into pages. Send `help -N` to read page N, for example"
  , "`help -1`."
  , ""
  , "In usage lines `<...>` and capitals such as `N` stand for what you type."
  , ""
  ] ++ zipWith entry [0 :: Int ..] pages
  where entry n (title, _) = "`help -" <> T.pack (show n) <> "` - " <> title

page :: Int -> (T.Text, [T.Text]) -> T.Text
page n (title, body) = T.intercalate "\n" $
  ("**Page " <> T.pack (show n) <> ", " <> title <> "**") : "" : body

-- Nothing unless the message is `help`, alone or followed by one `-` option. An
-- option that names no page gets the index.
helpReply :: T.Text -> Maybe T.Text
helpReply message = case T.words (T.toLower message) of
  ["help"] -> Just index
  ["help", option] | "-" `T.isPrefixOf` option -> Just (chosen option)
  ["help", "--", _] -> Just index
  _ -> Nothing
  where
    chosen option = fromMaybe index $ lookup option
      [ ("-" <> T.pack (show n), page n entry) | (n, entry) <- zip [0 ..] pages ]

helpAction :: BotAction GlobalState
helpAction = BotAction
  { botActionName = "Help"
  , matchMsg = onText (\_ txt -> isJust (helpReply txt))
  , runAction = \event _ -> case event of
      MessageCreate msg -> unless (userIsBot (messageAuthor msg)) $
        mapM_ (sendMessageSafe "Help" (messageChannelId msg))
          (helpReply (messageContent msg))
      _ -> return ()
  , actionMemBudget = Nothing
  }
