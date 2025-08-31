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

-- | Accelerando (gradual tempo increase) - placeholder implementation
accelerando :: Rational -> Music -> Music
accelerando factor music = 
  -- This would require more sophisticated tempo tracking
  augment (1 / factor) music

-- | Ritardando (gradual tempo decrease) - placeholder implementation  
ritardando :: Rational -> Music -> Music
ritardando factor music =
  augment factor music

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
