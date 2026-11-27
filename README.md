# discordBot

does some math stuff

### To run:
Add a `.env` file with the following content:
DISCORD_TOKEN=<your token>


### Implements:
Responds to the following commands:

- `ping` → `pong`
- `pong` → `ping`
- `fib N` → Returns the Nth Fibonacci number (supports negative indices)
- `rebase Num BaseA BaseB` → Converts `Num` from `BaseA` to `BaseB`, e.g.:
- - rebase 12 10 2 -> 1100
- - rebase 1100 2 10 -> 12
- - rebase 2 10 -2 -> 110
- - rebase 3 10 3/2 -> 20
- - A base is a whole number or a fraction `a/b`, either part may be negative. In lowest terms `|a|` is above `|b|` and at most 64, or the base is 1.
- `<math expression>` such as `1 + 2 * 3` -> Evaluates integer arithmetic, with `**` for powers and `^` for xor
- `solve <polynomial>` -> Parses and solves for roots with the hyper-Catalan power series. The word `solve` is optional, and `series` works too.
- `aberth <polynomial>` -> The same, solved with Aberth iteration.
- - Replies with the cleaned up polynomial and its roots, one `a + bi` per line
- `collatz N` → Shows the 3n+1 sequence, stopping time, and peak value
- `factorize N` → Prime factorization (Pollard rho-Brent, 2 s timeout). E.g.: `factorize 360` → `360 = 2^3 * 3^2 * 5`
- `pi N` (default 0) → 100 hex digits of π starting at position N, via the Bailey-Borwein-Plouffe spigot. Pipe through `rebase` to convert to another base.
- `e N` (default 0) → 100 decimal digits of e starting at position N, via `e = Σ 1/k!` in fixed-point Integer arithmetic. Pipe through `rebase` to convert to another base.
- `choose A | B | C` → Picks one option uniformly at random
- `coinflip` → Flips a coin (heads or tails)
- `help` -> Explains the help format and lists the pages, `help -0`, `help -1` and so on show one each
- `roll` Lable(NdK) e.g. : 
- - roll attack(2d8 electric(2d6 1d4)) →
```
Roll: (total = 24)
    attack: (total = 24)
        2d8: [4,6]

        electric: (total = 14)
            2d6: [6,4]
            1d4: [4]
```

### Passive detectors:
These don't need a command — they scan every message and respond if a pattern is found:

- **Factorial** — replies with the value of any `N!` it finds (e.g., `12!`)
- **Number properties** — for every integer in the message, lists which of *prime*,
  *happy*, *perfect*, *abundant* hold. Each property lives in its own file under
  `src/Bot/NumberProperties/` — drop a new file there and register it in `allProperties`
  to add another check.
- **Palindrome** — reports when a whole message (after stripping non-alphanumerics
  and lowercasing) reads the same forwards and backwards

