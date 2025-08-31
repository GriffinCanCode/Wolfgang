{-|
Module      : Wolfgang.Examples.Classical  
Description : Classical music examples demonstrating advanced Wolfgang techniques
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides classical music examples that demonstrate advanced
techniques in the Wolfgang DSL, including counterpoint, fugue, and
complex harmonic progressions.
-}

module Wolfgang.Examples.Classical
  ( -- * Bach Examples
    bachInvention
  , bachChoral
  , wellTemperedPrelude
    -- * Mozart Examples
  , mozartSonata
  , mozartMinuet
    -- * Beethoven Examples
  , beethovenSymphony5
  , moonlightSonata
    -- * Counterpoint Examples
  , simpleCanon
  , twoPartInvention
  , threePartFugue
    -- * Classical Forms
  , sonataExposition
  , rondo
  , theme_and_variations
    -- * Advanced Techniques
  , sequenceExample
  , augmentationExample
  , inversionExample
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.Combinators.Sequential
import Wolfgang.Combinators.Parallel
import Wolfgang.Combinators.Transform hiding (sequence)
import qualified Wolfgang.Combinators.Transform as Transform
import Wolfgang.Theory.Scales
import Wolfgang.Theory.Chords

-- | Bach Invention No. 1 (opening)
bachInvention :: Music
bachInvention = 
  let rightHand = seqM
        [ mkNote "C4" sixteenth, mkNote "D4" sixteenth, mkNote "E4" sixteenth, mkNote "F4" sixteenth
        , mkNote "G4" sixteenth, mkNote "A4" sixteenth, mkNote "B4" sixteenth, mkNote "C5" sixteenth
        , mkNote "D5" eighth, mkNote "G4" eighth, mkNote "E5" eighth, mkNote "G4" eighth
        ]
      leftHand = rest half +++ seqM
        [ mkNote "C3" sixteenth, mkNote "D3" sixteenth, mkNote "E3" sixteenth, mkNote "F3" sixteenth
        , mkNote "G3" sixteenth, mkNote "A3" sixteenth, mkNote "B3" sixteenth, mkNote "C4" sixteenth
        ]
  in rightHand ||| leftHand

-- | Bach Chorale harmonization
bachChoral :: Music
bachChoral = 
  let soprano = seqM [mkNote "G4" half, mkNote "G4" half, mkNote "A4" half, mkNote "B4" half]
      alto = seqM [mkNote "D4" half, mkNote "E4" half, mkNote "F#4" half, mkNote "G4" half]
      tenor = seqM [mkNote "B3" half, mkNote "C4" half, mkNote "D4" half, mkNote "D4" half]
      bass = seqM [mkNote "G3" half, mkNote "C3" half, mkNote "D3" half, mkNote "G2" half]
  in parM [soprano, alto, tenor, bass]

-- | Well-Tempered Clavier Prelude No. 1 (opening pattern)
wellTemperedPrelude :: Music
wellTemperedPrelude = 
  let pattern = seqM [mkNote "C4" eighth, mkNote "E4" eighth, mkNote "G4" eighth, mkNote "C5" eighth,
                     mkNote "E5" eighth, mkNote "G4" eighth, mkNote "C5" eighth, mkNote "E4" eighth]
  in times 4 pattern

-- | Mozart Sonata K545 opening
mozartSonata :: Music
mozartSonata = 
  let melody = seqM
        [ mkNote "C4" quarter, mkNote "E4" quarter, mkNote "G4" quarter, mkNote "C5" quarter
        , mkNote "B4" eighth, mkNote "A4" eighth, mkNote "B4" eighth, mkNote "G4" eighth
        , mkNote "A4" quarter, mkNote "F4" quarter
        ]
      accompaniment = times 8 (seqM [mkNote "C3" eighth, mkNote "G3" eighth, mkNote "E3" eighth])
  in melody ||| accompaniment

-- | Mozart Minuet
mozartMinuet :: Music
mozartMinuet = 
  let section_a = seqM
        [ mkNote "G4" quarter, mkNote "A4" eighth, mkNote "B4" eighth, mkNote "A4" eighth, mkNote "G4" eighth
        , mkNote "B4" quarter, mkNote "C5" quarter, mkNote "B4" quarter
        ]
      section_b = seqM
        [ mkNote "D5" quarter, mkNote "C5" eighth, mkNote "B4" eighth, mkNote "A4" eighth, mkNote "G4" eighth
        , mkNote "A4" quarter, mkNote "B4" quarter, mkNote "G4" quarter
        ]
  in section_a +++ section_b +++ section_a

-- | Beethoven Symphony No. 5 opening
beethovenSymphony5 :: Music
beethovenSymphony5 = 
  let motif = seqM [mkNote "G4" eighth, mkNote "G4" eighth, mkNote "G4" eighth, mkNote "Eb4" half]
      development = seqM [motif, transposeBy 2 motif, transposeBy 4 motif]
  in development

-- | Moonlight Sonata opening arpeggios
moonlightSonata :: Music
moonlightSonata = 
  let arpeggio = seqM [mkNote "C#3" eighth, mkNote "G#3" eighth, mkNote "C#4" eighth, 
                      mkNote "E4" eighth, mkNote "C#4" eighth, mkNote "G#3" eighth]
  in times 4 arpeggio

-- | Simple canon at the fifth
simpleCanon :: Music
simpleCanon = 
  let subject = seqM [mkNote "C4" quarter, mkNote "D4" quarter, mkNote "E4" quarter, mkNote "F4" quarter]
      answer = transposeBy 7 subject  -- Perfect fifth up
  in subject ||| (rest quarter +++ answer)

-- | Two-part invention style
twoPartInvention :: Music
twoPartInvention = 
  let subject = seqM 
        [ mkNote "C4" eighth, mkNote "D4" eighth, mkNote "E4" eighth, mkNote "F4" eighth
        , mkNote "G4" quarter, mkNote "C4" quarter
        ]
      countersubject = seqM
        [ mkNote "G3" quarter, mkNote "E3" quarter, mkNote "F3" quarter, mkNote "G3" quarter
        ]
      voice1 = subject +++ rest half +++ invertAround c4 subject
      voice2 = rest half +++ countersubject +++ subject
  in voice1 ||| voice2

-- | Three-part fugue exposition
threePartFugue :: Music
threePartFugue = 
  let subject = seqM [mkNote "C4" quarter, mkNote "G4" quarter, mkNote "E4" quarter, mkNote "C4" quarter]
      answer = transposeBy 7 subject  -- Fifth up
      
      voice1 = subject +++ rest whole +++ rest whole
      voice2 = rest whole +++ answer +++ rest whole  
      voice3 = rest whole +++ rest whole +++ subject
  in parM [voice1, voice2, voice3]

-- | Sonata form exposition
sonataExposition :: Music
sonataExposition = 
  let firstTheme = seqM [mkNote "C4" quarter, mkNote "E4" quarter, mkNote "G4" quarter, mkNote "C5" quarter]
      bridge = seqM [mkNote "G4" eighth, mkNote "A4" eighth, mkNote "B4" eighth, mkNote "C5" eighth]
      secondTheme = transposeBy 7 firstTheme  -- In dominant key
      codetta = seqM [mkNote "G4" quarter, mkNote "G4" quarter, mkNote "C5" half]
  in firstTheme +++ bridge +++ secondTheme +++ codetta

-- | Rondo form (ABACA)
rondo :: Music
rondo = 
  let refrain = seqM [mkNote "C4" quarter, mkNote "E4" quarter, mkNote "G4" quarter, mkNote "C4" quarter]
      episodeA = seqM [mkNote "F4" quarter, mkNote "A4" quarter, mkNote "C5" quarter, mkNote "F4" quarter]
      episodeB = seqM [mkNote "G4" quarter, mkNote "B4" quarter, mkNote "D5" quarter, mkNote "G4" quarter]
  in refrain +++ episodeA +++ refrain +++ episodeB +++ refrain

-- | Theme and variations
theme_and_variations :: Music
theme_and_variations = 
  let theme = seqM [mkNote "C4" quarter, mkNote "D4" quarter, mkNote "E4" quarter, mkNote "F4" quarter]
      var1 = augment 2 theme  -- Augmentation
      var2 = diminish (1/2) theme  -- Diminution
      var3 = invertAround c4 theme  -- Inversion
      var4 = retrograde theme  -- Retrograde
  in seqM [theme, var1, var2, var3, var4]

-- | Musical sequence example
sequenceExample :: Music
sequenceExample = 
  let motif = seqM [mkNote "C4" eighth, mkNote "E4" eighth, mkNote "G4" quarter]
  in Transform.sequence [0, 2, 4, 5, 7] motif  -- Ascending sequence

-- | Augmentation example
augmentationExample :: Music
augmentationExample = 
  let theme = seqM [mkNote "C4" quarter, mkNote "D4" quarter, mkNote "E4" quarter, mkNote "F4" quarter]
  in theme +++ augment 2 theme +++ augment 4 theme

-- | Inversion example
inversionExample :: Music
inversionExample = 
  let theme = seqM [mkNote "C4" quarter, mkNote "E4" quarter, mkNote "G4" quarter, mkNote "C5" quarter]
      inverted = invertAround c4 theme
      retrograde_inv = retrograde inverted
  in theme +++ inverted +++ retrograde_inv
