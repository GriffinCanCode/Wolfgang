{-|
Module      : Wolfgang.Combinators.Transform
Description : Musical transformations and manipulations
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides functions for transforming musical structures,
including transposition, inversion, retrograde, and rhythmic modifications.
-}

module Wolfgang.Combinators.Transform
  ( -- * Pitch Transformations
    transposeBy
  , transposeToKey
  , invertAround
    -- * Temporal Transformations  
  , retrograde
  , augment
  , diminish
    -- * Dynamic Transformations
  , crescendo
  , diminuendo
  , setDynamic
  , setVelocity
    -- * MIDI Transformations
  , setChannel
  , setProgram
    -- * Rhythmic Transformations
  , accelerando
  , ritardando
  , quantize
    -- * Composite Transformations
  , variations
  , sequence
  , development
    -- * Transform Application
  , (~>)
  , applyTransform
  , chainTransforms
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Duration
import Wolfgang.Core.Pitch
import Wolfgang.Combinators.Sequential (seqM)
import Prelude hiding (sequence)

-- | Transform application operator
infixl 7 ~>
(~>) :: Transform -> Music -> Music
(~>) = Transform

-- | Apply a transformation to music
applyTransform :: Transform -> Music -> Music
applyTransform = Transform

-- | Chain multiple transformations
chainTransforms :: [Transform] -> Music -> Music
chainTransforms [] m = m
chainTransforms (t:ts) m = chainTransforms ts (Transform t m)

-- | Transpose music by semitones
transposeBy :: Int -> Music -> Music
transposeBy semitones = Transform (Transpose semitones)

-- | Transpose to a specific key (simplified implementation)
transposeToKey :: PitchClass -> Music -> Music
transposeToKey targetKey music = 
  -- This is a simplified implementation - a full version would analyze
  -- the current key and calculate the appropriate transposition
  transposeBy (pitchClassToInt targetKey) music

-- | Invert music around a pivot pitch
invertAround :: Pitch -> Music -> Music
invertAround pivot = Transform (Invert pivot)

-- | Reverse the temporal order of music (retrograde)
retrograde :: Music -> Music
retrograde = Transform Retrograde

-- | Augment rhythmic values (make slower)
augment :: Rational -> Music -> Music
augment factor = Transform (Augment factor)

-- | Diminish rhythmic values (make faster)  
diminish :: Rational -> Music -> Music
diminish factor = Transform (Diminish factor)

-- | Apply crescendo (gradual increase in volume)
crescendo :: Music -> Music
crescendo = Transform Crescendo

-- | Apply diminuendo (gradual decrease in volume)
diminuendo :: Music -> Music
diminuendo = Transform Diminuendo

-- | Set uniform dynamic level
setDynamic :: Dynamic -> Music -> Music
setDynamic dyn = mapNotes (\n -> n { noteDynamic = dyn })

-- | Set uniform velocity
setVelocity :: Velocity -> Music -> Music
setVelocity vel = mapNotes (\n -> n { noteVelocity = vel })

-- | Set MIDI channel
setChannel :: Channel -> Music -> Music
setChannel chan = Transform (SetChannel chan)

-- | Set MIDI program/instrument
setProgram :: Program -> Music -> Music
setProgram prog = Transform (SetProgram prog)

-- | Accelerando (gradual tempo increase) - proper implementation with tempo curve
accelerando :: Rational -> Music -> Music
accelerando endFactor music =
  let duration = musicDuration music
      segments = subdivideMusic 8 music  -- Divide into 8 segments for smooth curve
      factorCurve = accelerandoCurve endFactor (fromIntegral $ length segments)
  in applyTempoFactorsToSegments factorCurve segments

-- | Ritardando (gradual tempo decrease) - proper implementation with tempo curve  
ritardando :: Rational -> Music -> Music
ritardando endFactor music =
  let duration = musicDuration music
      segments = subdivideMusic 8 music  -- Divide into 8 segments for smooth curve
      factorCurve = ritardandoCurve endFactor (fromIntegral $ length segments)
  in applyTempoFactorsToSegments factorCurve segments

-- | Quantize music to a rhythmic grid
quantize :: Duration -> Music -> Music
quantize grid = mapNotes quantizeNote
  where
    quantizeNote n = n { noteDuration = quantizeDuration grid (noteDuration n) }

-- | Create variations of a theme using common transformations
variations :: Music -> [Music]
variations theme = 
  [ theme                                    -- Original
  , transposeBy 12 theme                     -- Octave higher
  , invertAround c4 theme                    -- Inversion
  , retrograde theme                         -- Retrograde
  , augment 2 theme                          -- Augmentation (slower)
  , diminish (1/2) theme                     -- Diminution (faster)
  , retrograde (invertAround c4 theme)      -- Retrograde inversion
  ]

-- | Create a sequence (repetition at different pitch levels)
sequence :: [Int] -> Music -> Music  
sequence intervals theme = seqM $ map (`transposeBy` theme) intervals

-- | Create a development section with various transformations
development :: Music -> Music
development theme = seqM
  [ theme
  , transposeBy 7 theme          -- Up a fifth
  , invertAround g4 theme        -- Invert around G
  , augment (3/2) theme          -- Slower
  , retrograde theme             -- Backwards
  , transposeBy (-5) theme       -- Down a fourth
  ]

-- Helper functions for tempo transformations

-- | Subdivide music into smaller segments for tempo curves
subdivideMusic :: Int -> Music -> [Music]
subdivideMusic numSegments music = 
  let totalDur = musicDuration music
      segmentDur = scaleDuration (1 / fromIntegral numSegments) totalDur
  in divideByDuration segmentDur music numSegments
  where
    divideByDuration :: Duration -> Music -> Int -> [Music]
    divideByDuration segDur m n
      | n <= 1 = [m]
      | otherwise = 
          let (firstPart, restPart) = splitMusicAt segDur m
          in firstPart : divideByDuration segDur restPart (n - 1)

-- | Split music at a specific duration point
splitMusicAt :: Duration -> Music -> (Music, Music)
splitMusicAt dur music = 
  if musicDuration music <= dur
    then (music, Empty)
    else case music of
      Seq m1 m2 -> 
        let dur1 = musicDuration m1
        in if dur1 <= dur
           then let (m2', rest) = splitMusicAt (dur `subtractDuration` dur1) m2
                in (Seq m1 m2', rest)
           else let (m1', rest1) = splitMusicAt dur m1
                in (m1', Seq rest1 m2)
      Par m1 m2 ->
        let (m1', rest1) = splitMusicAt dur m1
            (m2', rest2) = splitMusicAt dur m2
        in (Par m1' m2', Par rest1 rest2)
      _ -> if musicDuration music <= dur then (music, Empty) else (Empty, music)

-- | Generate accelerando curve (starts at 1.0, ends at endFactor)
accelerandoCurve :: Rational -> Int -> [Rational]
accelerandoCurve endFactor numSegments =
  [ 1 + (endFactor - 1) * (fromIntegral i / fromIntegral (numSegments - 1))
  | i <- [0..numSegments - 1] ]

-- | Generate ritardando curve (starts at 1.0, ends at endFactor)  
ritardandoCurve :: Rational -> Int -> [Rational]
ritardandoCurve endFactor numSegments =
  [ 1 + (endFactor - 1) * (fromIntegral i / fromIntegral (numSegments - 1))
  | i <- [0..numSegments - 1] ]

-- | Apply tempo factors to music segments
applyTempoFactorsToSegments :: [Rational] -> [Music] -> Music
applyTempoFactorsToSegments factors segments =
  seqM $ zipWith (\factor segment -> augment (1 / factor) segment) factors segments

-- | Subtract durations
subtractDuration :: Duration -> Duration -> Duration
subtractDuration (Duration d1) (Duration d2) = Duration (max 0 (d1 - d2))
