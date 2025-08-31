{-|
Module      : Wolfgang.Combinators.Parallel
Description : Combinators for parallel composition of music
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides combinators for parallel musical composition,
allowing pieces to be played simultaneously.
-}

module Wolfgang.Combinators.Parallel
  ( -- * Parallel Composition
    (|||)
  , parM
  , parWith
    -- * Harmonic Combinations
  , harmonize
  , harmonizeWith
  , doubleAt
    -- * Polyphonic Structures
  , counterpoint
  , canon
  , fugue
    -- * Layering
  , layer
  , overlay
  , underlay
    -- * Utilities
  , above
  , below
  , blend
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Duration
import Wolfgang.Combinators.Sequential ((+++) )
import Wolfgang.Core.Music (rest)

-- | Parallel composition operator (same precedence as +++, right associative)
infixr 6 |||
(|||) :: Music -> Music -> Music
(|||) = Par

-- | Compose a list of music in parallel
parM :: [Music] -> Music
parM [] = empty
parM [m] = m
parM (m:ms) = m ||| parM ms

-- | Compose a list in parallel with padding
parWith :: Music -> [Music] -> Music
parWith _ [] = empty
parWith _ [m] = m
parWith padding ms = 
  let maxDur = maximum $ map musicDuration ms
      padded = map (padToLength maxDur padding) ms
  in parM padded
  where
    padToLength targetDur pad m =
      let currentDur = musicDuration m
          extraDur = targetDur - currentDur
      in if extraDur > Duration 0
         then m +++ pad  -- Just add the padding music directly
         else m

-- | Harmonize a melody with parallel voices
harmonize :: [Int] -> Music -> Music
harmonize intervals melody = 
  parM $ melody : map (`transposeMusic` melody) intervals
  where
    transposeMusic semitones = mapNotes (transpose semitones)

-- | Harmonize with specific harmonic parts
harmonizeWith :: [Music] -> Music -> Music
harmonizeWith harmonies melody = parM (melody : harmonies)

-- | Double a melody at a specific interval
doubleAt :: Int -> Music -> Music
doubleAt interval melody = melody ||| transposeMusic interval melody
  where
    transposeMusic semitones = mapNotes (transpose semitones)

-- | Create counterpoint between two melodies
counterpoint :: Music -> Music -> Music
counterpoint = (|||)

-- | Create a canon (delayed repetition)
canon :: Duration -> Music -> Music
canon delay melody = melody ||| (rest delay +++ melody)

-- | Create a simple fugue subject with answer
fugue :: Int -> Duration -> Music -> Music  
fugue answerInterval delay subject =
  let answer = mapNotes (transpose answerInterval) subject
  in subject ||| (rest delay +++ answer)

-- | Layer multiple musical parts
layer :: [Music] -> Music
layer = parM

-- | Overlay music on top of existing music
overlay :: Music -> Music -> Music
overlay = (|||)

-- | Underlay music beneath existing music (same as overlay)
underlay :: Music -> Music -> Music
underlay = flip (|||)

-- | Play one music above another (semantic alias for |||)
above :: Music -> Music -> Music
above = (|||)

-- | Play one music below another
below :: Music -> Music -> Music  
below = flip (|||)

-- | Blend multiple musical parts together
blend :: [Music] -> Music
blend = parM
