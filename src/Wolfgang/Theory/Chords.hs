{-|
Module      : Wolfgang.Theory.Chords
Description : Chord definitions and chord-based operations
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides chord definitions, chord construction functions,
and harmonic analysis utilities.
-}

module Wolfgang.Theory.Chords
  ( -- * Chord Types
    ChordType(..)
  , ChordQuality(..)
  , Inversion(..)
    -- * Chord Construction
  , buildChord
  , buildTriad
  , buildSeventh
  , buildExtended
    -- * Common Chords
  , major, minor, diminished, augmented
  , major7, minor7, dominant7, diminished7
  , major9, minor9, dominant9
    -- * Chord Operations
  , invertChord
  , transposeChord
  , voiceChord
    -- * Chord Analysis
  , analyzeChord
  , chordTones
  , chordRoot
  , chordQuality
    -- * Progressions
  , romanNumeral
  , commonProgressions
  , ii_V_I, vi_IV_I_V
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Pitch  
import Wolfgang.Core.Duration
import Wolfgang.Core.Music
import Wolfgang.Theory.Scales hiding (Major, Minor)
import qualified Wolfgang.Theory.Scales as Scales
import Data.Maybe (catMaybes)

-- | Chord type representation
data ChordType = ChordType
  { chordTypeRoot     :: PitchClass
  , chordTypeQuality  :: ChordQuality
  , chordTypeInversion :: Inversion
  , chordTypeExtensions :: [Int]  -- Additional intervals (7, 9, 11, 13), negative = omit
  , chordTypeBass     :: Maybe PitchClass  -- Bass note for slash chords
  } deriving (Eq, Show)

-- | Chord quality
data ChordQuality
  = MajorChord
  | MinorChord  
  | DiminishedChord
  | AugmentedChord
  | DominantChord
  deriving (Eq, Show, Enum)

-- | Chord inversion
data Inversion
  = RootPosition    -- Root in bass
  | FirstInversion  -- Third in bass
  | SecondInversion -- Fifth in bass  
  | ThirdInversion  -- Seventh in bass
  deriving (Eq, Show, Enum)

-- | Build a chord from a chord type
buildChord :: ChordType -> Octave -> Duration -> Velocity -> Dynamic -> Chord
buildChord (ChordType root quality inversion extensions bassNote) octave dur vel dyn =
  let intervals = getChordIntervals quality extensions
      pitches = map (\i -> Pitch (pitchClassAdd root i) octave) intervals
      notes = map (\p -> Note p dur vel dyn) pitches
      -- Add bass note if specified (for slash chords)
      bassNotes = case bassNote of
        Just bass -> [Note (Pitch bass (Octave (getOctave octave - 1))) dur vel dyn]
        Nothing -> []
      allNotes = bassNotes ++ notes
      invertedNotes = applyInversion inversion allNotes
  in Chord invertedNotes dur
  where
    getOctave (Octave n) = n

-- | Get chord intervals for different qualities
getChordIntervals :: ChordQuality -> [Int] -> [Int]
getChordIntervals quality extensions = 
  let baseIntervals = case quality of
        MajorChord -> [0, 4, 7]        -- Root, major third, fifth
        MinorChord -> [0, 3, 7]        -- Root, minor third, fifth
        DiminishedChord -> [0, 3, 6]   -- Root, minor third, diminished fifth
        AugmentedChord -> [0, 4, 8]    -- Root, major third, augmented fifth
        DominantChord -> [0, 4, 7, 10] -- Root, major third, fifth, minor seventh
      -- Handle omitted notes (negative intervals) and extensions
      (toAdd, toRemove) = partition (>= 0) extensions
      finalIntervals = baseIntervals ++ toAdd
      -- Remove omitted intervals (absolute value of negative numbers)
  in filter (\i -> i `notElem` map abs toRemove) finalIntervals
  where
    partition pred xs = (filter pred xs, filter (not . pred) xs)

-- | Apply chord inversion
applyInversion :: Inversion -> [Note] -> [Note]
applyInversion RootPosition notes = notes
applyInversion FirstInversion (n1:n2:n3:rest) = n2:n3:transposeNote 12 n1:rest
applyInversion SecondInversion (n1:n2:n3:rest) = n3:transposeNote 12 n1:transposeNote 12 n2:rest
applyInversion ThirdInversion (n1:n2:n3:n4:rest) = n4:transposeNote 12 n1:transposeNote 12 n2:transposeNote 12 n3:rest
applyInversion _ notes = notes  -- Not enough notes for inversion

-- | Transpose a note by semitones
transposeNote :: Int -> Note -> Note
transposeNote semitones note = note { notePitch = transpose semitones (notePitch note) }

-- | Build simple triad
buildTriad :: PitchClass -> ChordQuality -> Octave -> Duration -> Velocity -> Dynamic -> Chord
buildTriad root quality octave dur vel dyn =
  buildChord (ChordType root quality RootPosition [] Nothing) octave dur vel dyn

-- | Build seventh chord
buildSeventh :: PitchClass -> ChordQuality -> Octave -> Duration -> Velocity -> Dynamic -> Chord
buildSeventh root quality octave dur vel dyn =
  let seventhInterval = if quality == DominantChord then 10 else 11  -- Minor 7th vs Major 7th
  in buildChord (ChordType root quality RootPosition [seventhInterval] Nothing) octave dur vel dyn

-- | Build extended chord (9th, 11th, 13th)
buildExtended :: PitchClass -> ChordQuality -> [Int] -> Octave -> Duration -> Velocity -> Dynamic -> Chord
buildExtended root quality extensions octave dur vel dyn =
  buildChord (ChordType root quality RootPosition extensions Nothing) octave dur vel dyn

-- | Common chord constructors
major, minor, diminished, augmented :: PitchClass -> Octave -> Duration -> Velocity -> Dynamic -> Chord
major root = buildTriad root MajorChord
minor root = buildTriad root MinorChord  
diminished root = buildTriad root DiminishedChord
augmented root = buildTriad root AugmentedChord

-- | Seventh chord constructors
major7, minor7, dominant7, diminished7 :: PitchClass -> Octave -> Duration -> Velocity -> Dynamic -> Chord
major7 root oct dur vel dyn = buildChord (ChordType root MajorChord RootPosition [11] Nothing) oct dur vel dyn
minor7 root oct dur vel dyn = buildChord (ChordType root MinorChord RootPosition [10] Nothing) oct dur vel dyn
dominant7 root = buildTriad root DominantChord  -- Already includes minor 7th
diminished7 root oct dur vel dyn = buildChord (ChordType root DiminishedChord RootPosition [9] Nothing) oct dur vel dyn

-- | Ninth chord constructors  
major9, minor9, dominant9 :: PitchClass -> Octave -> Duration -> Velocity -> Dynamic -> Chord
major9 root oct dur vel dyn = buildChord (ChordType root MajorChord RootPosition [11, 14] Nothing) oct dur vel dyn
minor9 root oct dur vel dyn = buildChord (ChordType root MinorChord RootPosition [10, 14] Nothing) oct dur vel dyn  
dominant9 root oct dur vel dyn = buildChord (ChordType root DominantChord RootPosition [14] Nothing) oct dur vel dyn

-- | Invert a chord
invertChord :: Inversion -> Chord -> Chord
invertChord inv (Chord notes dur) = Chord (applyInversion inv notes) dur

-- | Transpose a chord
transposeChord :: Int -> Chord -> Chord
transposeChord semitones (Chord notes dur) = 
  Chord (map (transposeNote semitones) notes) dur

-- | Voice a chord across multiple octaves
voiceChord :: [Octave] -> ChordType -> Duration -> Velocity -> Dynamic -> [Chord]
voiceChord octaves chordType dur vel dyn = 
  map (\oct -> buildChord chordType oct dur vel dyn) octaves

-- | Analyze a chord to determine its type
analyzeChord :: Chord -> Maybe ChordType
analyzeChord (Chord notes _) = 
  case notes of
    [] -> Nothing
    (rootNote:_) -> 
      let rootPc = getPitchClass (notePitch rootNote)
          intervals = map (intervalFromRoot rootPc) notes
          quality = identifyQuality intervals
      in Just $ ChordType rootPc quality RootPosition [] Nothing
  where
    getPitchClass (Pitch pc _) = pc
    intervalFromRoot root note = 
      let Pitch pc _ = notePitch note
      in (pitchClassToInt pc - pitchClassToInt root) `mod` 12
    
    identifyQuality intervals
      | 4 `elem` intervals && 7 `elem` intervals = MajorChord
      | 3 `elem` intervals && 7 `elem` intervals = MinorChord
      | 3 `elem` intervals && 6 `elem` intervals = DiminishedChord
      | 4 `elem` intervals && 8 `elem` intervals = AugmentedChord
      | otherwise = MajorChord  -- Default

-- | Get chord tones as pitch classes
chordTones :: ChordType -> [PitchClass]
chordTones (ChordType root quality _ extensions _) =
  let intervals = getChordIntervals quality extensions
  in map (pitchClassAdd root) intervals

-- | Get chord root
chordRoot :: ChordType -> PitchClass
chordRoot = chordTypeRoot

-- | Get chord quality
chordQuality :: ChordType -> ChordQuality  
chordQuality = chordTypeQuality

-- | Roman numeral analysis for chord progressions
romanNumeral :: Scale -> Int -> Maybe ChordType
romanNumeral scale degree = case scaleDegree scale degree of
  Just root -> Just $ ChordType root (inferQuality scale degree) RootPosition [] Nothing
  Nothing -> Nothing
  where
    inferQuality (Scale _ Scales.Major _) deg
      | deg `elem` [1, 4, 5] = MajorChord      -- I, IV, V are major
      | deg `elem` [2, 3, 6] = MinorChord      -- ii, iii, vi are minor  
      | deg == 7 = DiminishedChord             -- vii° is diminished
      | otherwise = MajorChord
    inferQuality (Scale _ Scales.Minor _) deg
      | deg `elem` [3, 6, 7] = MajorChord      -- III, VI, VII are major
      | deg `elem` [1, 4, 5] = MinorChord      -- i, iv, v are minor
      | deg == 2 = DiminishedChord             -- ii° is diminished
      | otherwise = MinorChord
    inferQuality _ _ = MajorChord

-- | Common chord progressions
commonProgressions :: Scale -> [[ChordType]]
commonProgressions scale = catMaybes $ map (mapM (romanNumeral scale)) 
  [ [1, 4, 5, 1]     -- I-IV-V-I
  , [1, 6, 4, 5]     -- I-vi-IV-V
  , [6, 4, 1, 5]     -- vi-IV-I-V
  , [2, 5, 1]        -- ii-V-I
  ]

-- | ii-V-I progression (jazz standard)
ii_V_I :: Scale -> Maybe [ChordType]
ii_V_I scale = mapM (romanNumeral scale) [2, 5, 1]

-- | vi-IV-I-V progression (pop standard)
vi_IV_I_V :: Scale -> Maybe [ChordType]
vi_IV_I_V scale = mapM (romanNumeral scale) [6, 4, 1, 5]
