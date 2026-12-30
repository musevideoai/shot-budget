{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE StrictData #-}

-- |
-- Module      : Video.ShotBudget
-- Description : Credit budgeting for planned video shots and extra takes
-- Copyright   : (c) 2026 Muse Video
-- License     : MIT
-- Maintainer  : support@muse-video.ai
-- Stability   : experimental
--
-- Pure calculations for estimating how many credits a planned sequence of
-- video takes requires, how many shots fit in order within a fixed balance,
-- and how long an additional cutaway clip can be with the remaining credits.
--
-- All arithmetic uses arbitrary-precision 'Integer' values to prevent overflow
-- on large balances or high per-second rates. The library performs no I/O and
-- depends only on @base@.
--
-- === Worked example
--
-- Suppose you have @105@ credits remaining at a linear rate of @4@ credits per
-- second, with a 10-second demo shot and a 5-second closing shot still
-- planned:
--
-- >>> quote 105 4 [10, 5]
-- Right (BudgetQuote {reservedCredits = 60, remainingCredits = 45, extraSeconds = Just 11, affordableShots = 2})
--
-- Reserving @60@ credits leaves @45@ credits, which covers one additional
-- 11-second clip (44 credits) under the default 4–30 second bounds.
module Video.ShotBudget
  ( -- * Core types
    ClipBounds (..)
  , BudgetQuote (..)
  , BudgetError (..)
    -- * Clip duration bounds
  , defaultBounds
  , mkClipBounds
    -- * Budget estimation
  , quote
  , quoteWith
  , planExtraClips
  ) where

import Data.List (foldl')

-- | Inclusive minimum and maximum allowed duration (in whole seconds) for a
-- single video take.
data ClipBounds = ClipBounds
  { minSeconds :: !Integer
    -- ^ Shortest valid clip duration in whole seconds (must be positive).
  , maxSeconds :: !Integer
    -- ^ Longest valid clip duration in whole seconds (must be @>= minSeconds@).
  }
  deriving (Eq, Show)

-- | Result of evaluating a planned shot list against a credit balance and
-- per-second rate.
data BudgetQuote = BudgetQuote
  { reservedCredits :: !Integer
    -- ^ Total credits required by all planned shots in the input list.
  , remainingCredits :: !Integer
    -- ^ Credits remaining after reserving the full shot list. A negative value
    -- indicates the shortfall needed to cover the entire plan.
  , extraSeconds :: !(Maybe Integer)
    -- ^ Longest single additional take (clamped to 'maxSeconds') that fits in
    -- 'remainingCredits', or 'Nothing' if fewer than 'minSeconds' can be
    -- afforded.
  , affordableShots :: !Int
    -- ^ Length of the longest prefix of planned shots that fits sequentially
    -- within the initial balance without skipping ahead.
  }
  deriving (Eq, Show)

-- | Validation errors returned when inputs violate domain invariants.
data BudgetError
  = NegativeBalance !Integer
    -- ^ The available credit balance was less than zero.
  | NonPositiveRate !Integer
    -- ^ The per-second credit rate was zero or negative.
  | InvalidBounds !Integer !Integer
    -- ^ Clip duration bounds were non-positive or had @minSeconds > maxSeconds@.
  | DurationOutOfRange !Int !Integer !ClipBounds
    -- ^ A planned shot at the given 0-based index had a duration outside the
    -- active @ClipBounds@.
  deriving (Eq, Show)

-- | Default clip duration bounds: @4@ to @30@ whole seconds per take.
defaultBounds :: ClipBounds
defaultBounds = ClipBounds { minSeconds = 4, maxSeconds = 30 }

-- | Smart constructor that validates inclusive clip duration bounds.
--
-- >>> mkClipBounds 4 30
-- Right (ClipBounds {minSeconds = 4, maxSeconds = 30})
--
-- >>> mkClipBounds 10 5
-- Left (InvalidBounds 10 5)
mkClipBounds :: Integer -> Integer -> Either BudgetError ClipBounds
mkClipBounds lo hi
  | lo < 1 || hi < lo = Left (InvalidBounds lo hi)
  | otherwise         = Right (ClipBounds lo hi)

-- | Estimate a shot list using 'defaultBounds' (4–30 seconds per take).
--
-- Arguments:
--
-- 1. Available credit balance (must be @>= 0@).
-- 2. Linear cost in credits per second (must be @>= 1@).
-- 3. Planned shot durations in whole seconds.
--
-- >>> quote 105 4 [10, 5]
-- Right (BudgetQuote {reservedCredits = 60, remainingCredits = 45, extraSeconds = Just 11, affordableShots = 2})
--
-- >>> quote 55 4 [10, 5]
-- Right (BudgetQuote {reservedCredits = 60, remainingCredits = -5, extraSeconds = Nothing, affordableShots = 1})
--
-- >>> quote 100 4 [3]
-- Left (DurationOutOfRange 0 3 (ClipBounds {minSeconds = 4, maxSeconds = 30}))
quote
  :: Integer
  -> Integer
  -> [Integer]
  -> Either BudgetError BudgetQuote
quote = quoteWith defaultBounds

-- | Estimate a shot list using explicit @ClipBounds@.
--
-- Validates the bounds, balance, rate, and every shot duration before
-- computing totals. Even when the full list exceeds the balance, a valid plan
-- returns @Right@ with a negative 'remainingCredits' shortfall and the exact
-- 'affordableShots' prefix count.
quoteWith
  :: ClipBounds
  -> Integer
  -> Integer
  -> [Integer]
  -> Either BudgetError BudgetQuote
quoteWith bounds balance rate durations = do
  validBounds <- mkClipBounds (minSeconds bounds) (maxSeconds bounds)
  validateBalance balance
  validateRate rate
  validateDurations validBounds durations
  let reserved = sumStrict durations * rate
      remaining = balance - reserved
      extra = maxExtraDuration validBounds rate remaining
      prefixCount = countAffordablePrefix balance rate durations
  Right
    BudgetQuote
      { reservedCredits  = reserved
      , remainingCredits = remaining
      , extraSeconds     = extra
      , affordableShots  = prefixCount
      }

-- | Greedily partition any remaining credits after reserving the planned shots
-- into additional clips within @ClipBounds@, taking maximum-length clips first
-- until fewer than 'minSeconds' remain.
--
-- Returns an empty list if the planned shots already consume or exceed the
-- balance, or if the leftover balance cannot cover 'minSeconds'.
--
-- >>> planExtraClips defaultBounds 260 4 [10, 5]
-- Right [30,20]
planExtraClips
  :: ClipBounds
  -> Integer
  -> Integer
  -> [Integer]
  -> Either BudgetError [Integer]
planExtraClips bounds balance rate durations = do
  validBounds <- mkClipBounds (minSeconds bounds) (maxSeconds bounds)
  q <- quoteWith validBounds balance rate durations
  Right (allocate validBounds rate (remainingCredits q))
  where
    allocate b r remCredits =
      case maxExtraDuration b r remCredits of
        Nothing -> []
        Just s  -> s : allocate b r (remCredits - s * r)

validateBalance :: Integer -> Either BudgetError ()
validateBalance b
  | b < 0     = Left (NegativeBalance b)
  | otherwise = Right ()

validateRate :: Integer -> Either BudgetError ()
validateRate r
  | r < 1     = Left (NonPositiveRate r)
  | otherwise = Right ()

validateDurations :: ClipBounds -> [Integer] -> Either BudgetError ()
validateDurations bounds = go 0
  where
    go _ [] = Right ()
    go !idx (d : ds)
      | d < minSeconds bounds || d > maxSeconds bounds =
          Left (DurationOutOfRange idx d bounds)
      | otherwise = go (idx + 1) ds

maxExtraDuration :: ClipBounds -> Integer -> Integer -> Maybe Integer
maxExtraDuration bounds rate remCredits
  | remCredits < minSeconds bounds * rate = Nothing
  | otherwise = Just (min (maxSeconds bounds) (remCredits `div` rate))

countAffordablePrefix :: Integer -> Integer -> [Integer] -> Int
countAffordablePrefix initialBalance rate = go 0 initialBalance
  where
    go !n _ [] = n
    go !n !remCredits (d : ds) =
      let cost = d * rate
      in if cost <= remCredits
           then go (n + 1) (remCredits - cost) ds
           else n

sumStrict :: [Integer] -> Integer
sumStrict = foldl' (+) 0
