{-# LANGUAGE OverloadedStrings #-}
module Bot.HelpAction (helpAction, mathHelpAction) where

import Discord.Types
import Control.Monad (void)
import qualified Data.Text as T
import Bot.Util (sendMessageSafe)

import Bot.Types

helpText :: T.Text
helpText = T.intercalate "\n"
  [ "**Available Commands:**"
  , ""
  , "**ping** - Responds with `Pong!`"
  , "**pong** - Responds with `Ping!`"
  , ""
  , "**roll** `Label(NdK)` - Roll dice with optional labels and nesting."
  , "  Example: `roll attack(2d8 electric(2d6 1d4))`"
  , ""
  , "**calc** `<expression>` - Evaluate a math expression. Supports +, -, *, /, ^, %, and bitwise ops."
  , "  Example: `calc 1 + 2 * (3 + 4)`"
  , ""
  , "**solve** `<polynomial>` - Finds all roots. The word `solve` is optional."
  , "  Example: `solve x^3 - 2x - 5`"
  , ""
  , "**arbeth** `<polynomial>` - The same with the other solver."
  , "  Example: `arbeth x^2 - 1`"
  , ""
  , "**fib** `N` - Returns the Nth Fibonacci number (supports negative indices)."
  , "  Example: `fib 10`"
  , ""
  , "**rebase** `Num BaseA BaseB` - Converts a number from one base to another."
  , "  Example: `rebase 12 10 2` -> `1100`. Bases can be -2 or 3/2."
  , ""
  , "**collatz** `N` - Shows the 3n+1 sequence and stopping time."
  , "  Example: `collatz 27`"
  , ""
  , "**factorize** `N` - Prime factorization (Pollard rho-Brent, 2s timeout)."
  , "  Example: `factorize 360` -> `360 = 2^3 * 3^2 * 5`"
  , ""
  , "**pi** `N` (default 0) - 100 hex digits of pi starting at position N."
  , "  Pipe through `rebase` if you want another base."
  , "  Example: `pi 0` -> `3.243F6A8885A308D31319...`"
  , ""
  , "**e** `N` (default 0) - 100 decimal digits of e starting at position N."
  , "  Pipe through `rebase` if you want another base."
  , "  Example: `e 0` -> `2.71828182845904523536...`"
  , ""
  , "**choose** `A | B | C` - Picks one option uniformly at random."
  , "  Example: `choose pizza | sushi | tacos`"
  , ""
  , "**coinflip** - Flips a coin (heads or tails)."
  , ""
  , "**img** `<pipeline>` - Image pipeline. Apply ops like `flip`, `invert`, "
  , "  `rotate 90`, `stretch 0 200` to an image, chained with `|`. The image"
  , "  comes from (in order) the attachment on this message, the replied-to"
  , "  message, or the most recent image in the channel."
  , "  Example: `img flip | invert | grayscale`"
  , "  Run `img help` for the full op catalogue, caps, and meta-commands"
  , "  (define / undefine / list / show)."
  , ""
  , "**help -- math** - Longer help with the math behind each command."
  , ""
  , "**Detectors:**"
  , "These aren't commands - they automatically scan every message and respond when they spot a pattern."
  , ""
  , "**Factorial** - Detects `N!` in messages and computes the result."
  , "  Example: `I wonder what 12! is`"
  , ""
  , "**Number properties** - For each integer in a message, lists which of"
  , "  *prime*, *happy*, *perfect*, *abundant*, *narcissistic*, *fibonacci*, *triangular*"
  , "  it satisfies."
  , "  Example: `is 17 a big number, and what about 6?`"
  , ""
  , "**Palindrome** - Detects when a whole message reads the same forwards and backwards."
  , "  Example: `A man a plan a canal Panama`"
  ]

mathHelpTextCommands :: T.Text
mathHelpTextCommands = T.intercalate "\n"
  [ "**Math behind the commands:**"
  , ""
  , "**roll** - Picks uniform random integers (every face equally likely), one"
  , "  random draw per die. Nested groups add up their children's totals."
  , ""
  , "**calc** - Reads your text left-to-right into a little tree of operations,"
  , "  then evaluates it. Supports `+ - * / ^ (power) % (remainder)` and bitwise"
  , "  operators, using the usual order of operations."
  , ""
  , "**solve** - Works on a polynomial in `x` (a sum of terms like `3x^2 - 2x + 1`)."
  , "  A 'root' is an x that makes it equal 0, and may be complex. It uses the"
  , "  hyper-Catalan series, which counts the ways to cut a polygon into smaller"
  , "  ones. A few terms give a step toward a root, which is then divided out."
  , ""
  , "**arbeth** - Aberth iteration: one guess per root, all improved together,"
  , "  each pushed away from the others."
  , ""
  , "**fib** - Fibonacci numbers: 0, 1, 1, 2, 3, 5, 8, ... where each one is the"
  , "  sum of the previous two. Uses a 'fast doubling' shortcut so it needs only"
  , "  about log2(N) steps instead of N. Negative N is handled by the identity"
  , "  F(-n) = (-1)^(n+1) * F(n)."
  , ""
  , "**rebase** - Reads the digits as a number in the starting base, then"
  , "  repeatedly divides to rewrite it in the target base. Digits run 0-9, A-Z,"
  , "  a-z, + and /. In base a/b they stop below |a|, which is at most 64."
  , ""
  , "**collatz** - Plays out the 3n+1 rule directly: if n is even, halve it; if"
  , "  odd, replace it with 3n+1; repeat. 'Stopping time' is how many steps it"
  , "  takes to reach 1; 'peak' is the largest value seen on the way. (Nobody has"
  , "  proven this always reaches 1, but it has been checked for every number up"
  , "  to about 2^68.)"
  , ""
  , "**factorize** - Splits a number into its prime factors (a prime is a number"
  , "  divisible only by 1 and itself, e.g. 360 = 2*2*2*3*3*5). It first divides"
  , "  out every prime up to 10000 (so common small factors peel off even when n"
  , "  is huge), then checks whether what's left is prime using the Miller-Rabin"
  , "  test (a fast check for primality). If the leftover is still composite (not"
  , "  prime) it hunts for a factor with Pollard's rho algorithm. Gives up after"
  , "  2 seconds."
  , ""
  , "**pi** - Uses the Bailey-Borwein-Plouffe (BBP) formula, a series that can"
  , "  compute a base-16 (hexadecimal) digit of pi at any position without first"
  , "  computing the earlier digits:"
  , "    pi = sum over k>=0 of 16^(-k) * ( 4/(8k+1) - 2/(8k+4)"
  , "                                      - 1/(8k+5) - 1/(8k+6) )."
  , "  Output is hexadecimal because the formula is naturally base-16; pipe it"
  , "  through `rebase` to convert to another base."
  , ""
  , "**e** - Uses the Taylor series e = sum over k>=0 of 1/k!. Each term shrinks"
  , "  super-fast (k! grows quickly) so only ~N/log(N) terms are needed for N"
  , "  digits. The partial sum is built by binary splitting: recursively"
  , "  combine pairs (P, Q) representing exact rationals so that one big"
  , "  divide at the end produces the decimal expansion. This avoids any"
  , "  per-step truncation and lets GMP's fast bignum multiplication kick"
  , "  in (O(M(prec) log prec) instead of O(M*prec) for the left-to-right"
  , "  sum). Unlike pi there is no known way to pick out the n-th digit"
  , "  directly, so all digits up to position N+100 are computed and the"
  , "  tail is sliced off. Output is decimal because no other base has a"
  , "  faster formula; pipe through `rebase` to convert."
  ]

mathHelpTextDetectors :: T.Text
mathHelpTextDetectors = T.intercalate "\n"
  [ "**Detectors:**"
  , ""
  , "**Factorial** - `N!` means N * (N-1) * ... * 2 * 1. Computes the exact value"
  , "  when N is small; for large N it only estimates how many digits the answer"
  , "  has, using Kamenetsky's formula:"
  , "    digits(N!) ~ floor( N * log10(N/e) + log10(2*pi*N)/2 ) + 1,"
  , "  where e ~ 2.718 and floor() rounds down."
  , ""
  , "**Number properties:** for each whole number in the message it reports which"
  , "  of the following it is:"
  , "  - prime: divisible only by 1 and itself. Checked with the Miller-Rabin"
  , "    primality test (exact for small numbers; for large ones, 5 random checks"
  , "    plus a quick pre-filter)."
  , "  - happy: repeatedly replace the number by the sum of the squares of its"
  , "    digits. If you reach 1 it is happy; if you fall into the loop"
  , "    4 -> 16 -> 37 -> 58 -> 89 -> 145 -> 42 -> 20 -> 4 it is not."
  , "  - perfect: equals the sum of its smaller divisors, e.g. 6 = 1 + 2 + 3."
  , "  - abundant: the sum of its smaller divisors is bigger than the number."
  , "  - narcissistic: equals the sum of its own digits, each raised to the power"
  , "    of how many digits there are, e.g. 153 = 1^3 + 5^3 + 3^3."
  , "  - fibonacci: appears in the Fibonacci sequence (see fib above); reported"
  , "    as fibonacci(k) where k is its position in the sequence."
  , "  - triangular: can be arranged as a triangle of dots, i.e. equals"
  , "    1 + 2 + ... + k for some k. Checked by testing whether 8n + 1 is a"
  , "    perfect square."
  , "  (The sum of divisors is found by scanning up to the square root of n and"
  , "  pairing each divisor d with n/d.)"
  , ""
  , "**Palindrome** - reads the same forwards and backwards. We drop spaces and"
  , "  punctuation, lowercase everything, and compare the text to its reverse."
  ]

helpAction :: BotAction GlobalState
helpAction = BotAction
  { botActionName = "Help"
  , matchMsg = onText (\_ txt -> "help" `T.isPrefixOf` txt)
  , runAction = \event _ -> case event of
      MessageCreate msg ->
        void $ sendMessageSafe "Help" (messageChannelId msg) helpText
      _ -> return ()
  , actionMemBudget = Nothing
  }

mathHelpAction :: BotAction GlobalState
mathHelpAction = BotAction
  { botActionName = "Help:Math"
  , matchMsg = onText (\_ txt -> "help -- math" `T.isPrefixOf` T.toLower (T.strip txt))
  , runAction = \event _ -> case event of
      MessageCreate msg -> do
        void $ sendMessageSafe "Help:Math" (messageChannelId msg) mathHelpTextCommands
        void $ sendMessageSafe "Help:Math" (messageChannelId msg) mathHelpTextDetectors
      _ -> return ()
  , actionMemBudget = Nothing
  }
