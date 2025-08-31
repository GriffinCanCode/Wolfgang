{-|
Module      : Wolfgang.Core.Duration
Description : Duration values and arithmetic for musical timing
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides functions for working with musical durations, including
common note values, duration arithmetic, and timing calculations.
-}

module Wolfgang.Core.Duration
  ( -- * Duration Creation
    mkDuration
  , fromDouble
    -- * Common Durations
  , whole, half, quarter, eighth, sixteenth, thirtysecond
  , dottedHalf, dottedQuarter, dottedEighth
  , tripletQuarter, tripletEighth, tripletSixteenth
    -- * Duration Arithmetic  
  , addDuration
  , multiplyDuration
  , divideDuration
  , scaleDuration
    -- * Duration Analysis
  , durationToBeats
  , beatsToSeconds
  , durationToSeconds
    -- * Duration Utilities
  , isDivisibleBy
  , quantizeDuration
  , nearestDuration
    -- * Conversion
  , durationToRational
  , rationalToDuration
  ) where

import Wolfgang.Core.Types
import Data.Ratio (Rational, (%))

-- | Create a duration from a rational number of beats
mkDuration :: Rational -> Duration
mkDuration = Duration

-- | Create duration from rational
fromRational :: Rational -> Duration
fromRational = Duration

-- | Create duration from double (converted to rational)
fromDouble :: Double -> Duration
fromDouble d = Duration (toRational d)

-- | Common note durations in beats (4/4 time basis)
whole, half, quarter, eighth, sixteenth, thirtysecond :: Duration

-- Whole note = 4 beats
whole = Duration 4

-- Half note = 2 beats  
half = Duration 2

-- Quarter note = 1 beat
quarter = Duration 1

-- Eighth note = 1/2 beat
eighth = Duration (1 % 2)

-- Sixteenth note = 1/4 beat
sixteenth = Duration (1 % 4)

-- Thirty-second note = 1/8 beat
thirtysecond = Duration (1 % 8)

-- | Dotted durations (adds half the original duration)
dottedHalf, dottedQuarter, dottedEighth :: Duration

dottedHalf = Duration (3)      -- 2 + 1 = 3 beats
dottedQuarter = Duration (3 % 2)  -- 1 + 1/2 = 1.5 beats  
dottedEighth = Duration (3 % 4)   -- 1/2 + 1/4 = 3/4 beats

-- | Triplet durations (2/3 of the normal duration)
tripletQuarter, tripletEighth, tripletSixteenth :: Duration

tripletQuarter = Duration (2 % 3)     -- 2/3 of a quarter note
tripletEighth = Duration (1 % 3)      -- 2/3 of an eighth note
tripletSixteenth = Duration (1 % 6)   -- 2/3 of a sixteenth note

-- | Add two durations
addDuration :: Duration -> Duration -> Duration
addDuration (Duration d1) (Duration d2) = Duration (d1 + d2)

-- | Multiply duration by a scalar
multiplyDuration :: Rational -> Duration -> Duration  
multiplyDuration scalar (Duration d) = Duration (scalar * d)

-- | Divide duration by a scalar
divideDuration :: Duration -> Rational -> Duration
divideDuration (Duration d) divisor 
  | divisor /= 0 = Duration (d / divisor)
  | otherwise = error "Division by zero in duration"

-- | Scale duration by a rational factor
scaleDuration :: Rational -> Duration -> Duration
scaleDuration = multiplyDuration

-- | Extract beats from duration
durationToBeats :: Duration -> Rational
durationToBeats (Duration beats) = beats

-- | Convert beats to seconds given a tempo
beatsToSeconds :: Tempo -> Rational -> Double
beatsToSeconds (Tempo bpm) beats = 
  Prelude.fromRational $ (beats * 60) / bpm

-- | Convert duration to seconds given a tempo
durationToSeconds :: Tempo -> Duration -> Double
durationToSeconds tempo (Duration beats) = beatsToSeconds tempo beats

-- | Check if one duration is divisible by another
isDivisibleBy :: Duration -> Duration -> Bool
isDivisibleBy (Duration d1) (Duration d2) = 
  d2 /= 0 && (d1 / d2) == fromInteger (round (d1 / d2))

-- | Quantize duration to the nearest grid value
quantizeDuration :: Duration -> Duration -> Duration
quantizeDuration (Duration grid) (Duration dur) =
  let ratio = dur / grid
      rounded = fromInteger (round ratio)
  in Duration (rounded * grid)

-- | Find the nearest common duration to a given duration
nearestDuration :: Duration -> Duration
nearestDuration (Duration d) = 
  let commonDurations = [whole, half, quarter, eighth, sixteenth, thirtysecond,
                         dottedHalf, dottedQuarter, dottedEighth,
                         tripletQuarter, tripletEighth, tripletSixteenth]
      distances = map (\(Duration cd) -> abs (d - cd)) commonDurations
      minDistance = minimum distances
      nearestIdx = head [i | (i, dist) <- zip [0..] distances, dist == minDistance]
  in commonDurations !! nearestIdx

-- | Convert duration to rational
durationToRational :: Duration -> Rational
durationToRational (Duration r) = r

-- | Convert rational to duration
rationalToDuration :: Rational -> Duration
rationalToDuration = Duration

-- | Semigroup instance for Duration (addition)
instance Semigroup Duration where
  (<>) = addDuration

-- | Monoid instance for Duration (zero duration as identity)
instance Monoid Duration where
  mempty = Duration 0

-- | Num instance for Duration arithmetic
instance Num Duration where
  (Duration d1) + (Duration d2) = Duration (d1 + d2)
  (Duration d1) - (Duration d2) = Duration (d1 - d2)
  (Duration d1) * (Duration d2) = Duration (d1 * d2)
  abs (Duration d) = Duration (abs d)
  signum (Duration d) = Duration (signum d)
  fromInteger n = Duration (fromInteger n)

-- | Fractional instance for Duration
instance Fractional Duration where
  (Duration d1) / (Duration d2) = Duration (d1 / d2)
  fromRational = Duration
