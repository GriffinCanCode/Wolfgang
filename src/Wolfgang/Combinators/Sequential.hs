{-|
Module      : Wolfgang.Combinators.Sequential
Description : Combinators for sequential composition of music
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides combinators for sequential musical composition,
allowing pieces to be played one after another in time.
-}

module Wolfgang.Combinators.Sequential
  ( -- * Sequential Composition
    (+++)
  , seqM
  , seqWith
    -- * Repetition
  , times
  , timesM
  , cycle
  , cycleN
    -- * Patterns
  , pattern
  , motif
  , phrase
    -- * Specialized Sequences
  , scale
  , arpeggio
  , glissando
    -- * Utilities
  , before
  , after
  , between
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch (pitchToMidi, midiToPitch)
import Wolfgang.Core.Duration
import Data.Maybe (catMaybes)
import Prelude hiding (cycle)
import qualified Prelude as P

-- | Sequential composition operator (left associative)
infixl 6 +++
(+++) :: Music -> Music -> Music
(+++) = Seq

-- | Compose a list of music sequentially
seqM :: [Music] -> Music
seqM [] = empty
seqM [m] = m  
seqM (m:ms) = m +++ seqM ms

-- | Compose a list with a separator between each element
seqWith :: Music -> [Music] -> Music
seqWith _ [] = empty
seqWith _ [m] = m
seqWith sep (m:ms) = m +++ sep +++ seqWith sep ms

-- | Repeat music n times sequentially
times :: Int -> Music -> Music
times n m
  | n <= 0 = empty
  | n == 1 = m
  | otherwise = Repeat n m

-- | Repeat each element in a list n times sequentially
timesM :: Int -> [Music] -> Music
timesM n ms = seqM $ concatMap (replicate n) ms

-- | Create an infinite cycle of music (use with care!)
cycle :: [Music] -> Music
cycle [] = empty
cycle ms = seqM $ P.cycle ms

-- | Create a finite cycle of n repetitions
cycleN :: Int -> [Music] -> Music
cycleN n ms = seqM $ take n $ P.cycle ms

-- | Create a musical pattern from a list
pattern :: [Music] -> Music
pattern = seqM

-- | Create a motif (short musical idea) 
motif :: [Music] -> Music
motif = seqM

-- | Create a phrase (longer musical unit)
phrase :: [Music] -> Music
phrase = seqM

-- | Create a scale passage
scale :: [Pitch] -> Duration -> Velocity -> Dynamic -> Music
scale pitches noteDur vel dyn = 
  seqM $ map (\p -> mkNote' p noteDur vel dyn) pitches
  where
    mkNote' p d v dn = note p d v dn

-- | Create an arpeggio (broken chord)
arpeggio :: [Pitch] -> Duration -> Velocity -> Dynamic -> Music
arpeggio = scale  -- Same as scale for now

-- | Create a glissando between two pitches
glissando :: Pitch -> Pitch -> Duration -> Music
glissando startP endP totalDur =
  let startMidi = pitchToMidi startP
      endMidi = pitchToMidi endP
      MidiNote start = startMidi
      MidiNote end = endMidi
      steps = abs (end - start)
      stepDur = divideDuration totalDur (fromIntegral steps)
      direction = if end > start then 1 else -1
      midiNotes = take steps [start, start + direction ..]
      pitches = catMaybes $ map (midiToPitch . MidiNote) midiNotes
  in seqM $ map (\p -> note p stepDur (Velocity 80) MF) pitches
  where
    catMaybes [] = []
    catMaybes (Nothing:xs) = catMaybes xs
    catMaybes (Just x:xs) = x : catMaybes xs

-- | Play one music before another
before :: Music -> Music -> Music  
before = (+++)

-- | Play one music after another (same as +++, but different semantic emphasis)
after :: Music -> Music -> Music
after = flip (+++)

-- | Play music between two other pieces
between :: Music -> Music -> Music -> Music
between start end middle = start +++ middle +++ end
