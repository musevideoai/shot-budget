# shot-budget

A small, pure, dependency-free Haskell library for estimating the credit cost
of a planned video shot list and determining how many seconds of additional
footage fit within the remaining balance.

Companion to the Elm package
[elm-shot-budget](https://github.com/musevideoai/elm-shot-budget).

## Overview

Given:

- an available credit balance (`Integer`, `>= 0`),
- a linear per-second credit rate (`Integer`, `>= 1`), and
- a list of planned shot durations in whole seconds,

`Video.ShotBudget` calculates:

- `reservedCredits`: total credits required for all planned shots,
- `remainingCredits`: balance left after reserving the plan (negative if over budget),
- `extraSeconds`: longest single extra clip (clamped to clip bounds) affordable with the remaining credits, and
- `affordableShots`: length of the longest sequential prefix of planned shots that fits without skipping ahead.

All calculations run locally with arbitrary-precision `Integer` arithmetic and
require only `base`.

## Example

```haskell
import Video.ShotBudget

main :: IO ()
main = do
  -- Example: 105 credits at 4 credits/second with 10s and 5s shots planned
  print (quote 105 4 [10, 5])
  -- Right (BudgetQuote {reservedCredits = 60, remainingCredits = 45, extraSeconds = Just 11, affordableShots = 2})

  -- Shortfall example: 55 credits is 5 credits short; only the first shot fits
  print (quote 55 4 [10, 5])
  -- Right (BudgetQuote {reservedCredits = 60, remainingCredits = -5, extraSeconds = Nothing, affordableShots = 1})

  -- Partition remaining budget into multiple extra clips
  print (planExtraClips defaultBounds 260 4 [10, 5])
  -- Right [30,20]
```

Supply your own per-second rate and clip bounds (`mkClipBounds`) for the model
or workflow you are budgeting; the 4 credits/second example above is illustrative.

## Building and testing

```sh
cabal build
cabal test
cabal haddock
```

## License

MIT License. Maintained by [Muse Video](https://muse-video.ai/).
