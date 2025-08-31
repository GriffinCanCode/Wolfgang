{-|
Module      : Wolfgang.MIDI.Compile
Description : Compile Wolfgang music to MIDI events
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides functionality to compile Wolfgang music structures
into MIDI events with our own MIDI implementation.
-}

module Wolfgang.MIDI.Compile
  ( -- * Compilation
    compile
  , compileMusic
  , compileToMidiFile
    -- * Options
  , CompileOptions(..)
  , defaultCompileOptions
  ) where

import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration
import Wolfgang.MIDI.Types hiding (MidiNote)
import qualified Wolfgang.MIDI.Types as MIDI

import Data.List (sortBy)
import Data.Ord (comparing)

-- | Compile Wolfgang music to a MIDI file
compileToMidiFile :: CompileOptions -> Music -> MidiFile
compileToMidiFile opts music =
  let TicksPerQuarter division = optTicksPerQuarter opts
      track = compileToTrack opts music  
      header = MidiHeader 0 1 (optTicksPerQuarter opts)  -- Format 0, 1 track
  in MidiFile header [track]

-- | Compile Wolfgang music to a MIDI track
compileToTrack :: CompileOptions -> Music -> MidiTrack
compileToTrack opts music =
  let events = compile opts music
      sortedEvents = sortBy (comparing midiEventTime) events
      -- Add essential meta events at the beginning
      metaEvents = createMetaEvents opts
      -- Add end of track event
      endEvent = MidiEvent (MidiTime (getDurationTicks opts music)) (MetaEvent EndOfTrack)
      allEvents = metaEvents ++ sortedEvents ++ [endEvent]
  in MidiTrack allEvents

-- | Compile Wolfgang music to MIDI events
compile :: CompileOptions -> Music -> [MidiEvent]
compile opts music = compileMusic opts (MidiTime 0) music

-- | Compile music starting at a specific time
compileMusic :: CompileOptions -> MidiTime -> Music -> [MidiEvent]
compileMusic opts startTime music = case music of
  Empty -> []
  
  Tone n -> noteToEvents opts startTime n
  
  Silence (Rest dur) -> []  -- Rests produce no MIDI events
  
  Harmony c -> chordToEvents opts startTime c
  
  Seq m1 m2 ->
    let events1 = compileMusic opts startTime m1
        dur1Ticks = getDurationTicks opts m1
        nextTime = addMidiTime startTime (MidiTime dur1Ticks)
        events2 = compileMusic opts nextTime m2
    in events1 ++ events2
    
  Par m1 m2 ->
    let events1 = compileMusic opts startTime m1
        events2 = compileMusic opts startTime m2  
    in events1 ++ events2
    
  Transform t m -> applyTransform opts startTime t m
  
  Repeat n m ->
    let singleDurTicks = getDurationTicks opts m
    in concatMap (\i ->
         let offsetTime = addMidiTime startTime (MidiTime (i * singleDurTicks))
         in compileMusic opts offsetTime m) [0..n-1]

-- | Convert a Wolfgang note to MIDI events
noteToEvents :: CompileOptions -> MidiTime -> Note -> [MidiEvent]
noteToEvents opts startTime (Note pitch dur (Velocity vel) _) =
  let MidiNote midiNote = pitchToMidi pitch
      Channel chan = optDefaultChannel opts
      midiChan = MidiChannel chan
      midiVel = MidiVelocity vel
      
      -- Convert start time to delta time (simplified)
      deltaTime = startTime
      noteOnEvent = MidiEvent deltaTime (NoteOn midiChan (MIDI.MidiNote midiNote) midiVel)
      
      -- Calculate note duration in ticks
      durTicks = durationToTicks (optTicksPerQuarter opts) dur
      endTime = addMidiTime startTime (MidiTime durTicks)
      noteOffEvent = MidiEvent endTime (NoteOff midiChan (MIDI.MidiNote midiNote) midiVel)
  in [noteOnEvent, noteOffEvent]

-- | Convert a Wolfgang chord to MIDI events  
chordToEvents :: CompileOptions -> MidiTime -> Chord -> [MidiEvent]
chordToEvents opts startTime (Chord notes _) =
  concatMap (noteToEvents opts startTime) notes

-- | Apply transformation during compilation
applyTransform :: CompileOptions -> MidiTime -> Transform -> Music -> [MidiEvent]
applyTransform opts startTime transform music = case transform of
  Transpose semitones ->
    let transformed = mapNotes (\n -> n { notePitch = transpose semitones (notePitch n) }) music
    in compileMusic opts startTime transformed
    
  Invert pivot ->
    let transformed = mapNotes (\n -> n { notePitch = invert pivot (notePitch n) }) music
    in compileMusic opts startTime transformed
    
  Retrograde ->
    -- Reverse the events and adjust timing
    let events = compileMusic opts startTime music
        totalDur = getDurationTicks opts music  
        reversedEvents = reverse events
        -- Adjust timing for retrograde (simplified implementation)
    in map (adjustEventTime startTime totalDur) reversedEvents
    
  Augment factor ->
    let transformed = scaleMusicDurations factor music
    in compileMusic opts startTime transformed
    
  Diminish factor ->
    let transformed = scaleMusicDurations factor music
    in compileMusic opts startTime transformed
    
  -- Other transformations
  _ -> compileMusic opts startTime music

-- | Adjust event time for retrograde
adjustEventTime :: MidiTime -> Int -> MidiEvent -> MidiEvent
adjustEventTime (MidiTime startTime) totalDur event =
  let MidiTime eventTime = midiEventTime event
      newTime = startTime + totalDur - (eventTime - startTime)
  in event { midiEventTime = MidiTime newTime }

-- | Scale all durations in music by a factor
scaleMusicDurations :: Rational -> Music -> Music
scaleMusicDurations factor = mapNotes scaleNoteDur
  where
    scaleNoteDur n = n { noteDuration = scaleDuration factor (noteDuration n) }

-- | Convert duration to MIDI ticks
durationToTicks :: TicksPerQuarter -> Duration -> Int
durationToTicks (TicksPerQuarter tpq) dur =
  let beats = durationToRational dur
  in round (beats * fromIntegral tpq)

-- | Get total duration in ticks
getDurationTicks :: CompileOptions -> Music -> Int
getDurationTicks opts music = durationToTicks (optTicksPerQuarter opts) (musicDuration music)

-- | Add two MIDI times
addMidiTime :: MidiTime -> MidiTime -> MidiTime
addMidiTime (MidiTime t1) (MidiTime t2) = MidiTime (t1 + t2)

-- | Create essential meta events for DAW compatibility
createMetaEvents :: CompileOptions -> [MidiEvent]
createMetaEvents opts = 
  let Tempo bpm = optDefaultTempo opts
      microsecsPerQuarter = round (60000000.0 / realToFrac bpm)
      tempoEvent = MidiEvent (MidiTime 0) (MetaEvent (MIDI.SetTempo microsecsPerQuarter))
      -- Standard 4/4 time signature
      timeSigEvent = MidiEvent (MidiTime 0) (MetaEvent (MIDI.TimeSignature 4 2 24 8))  -- 4/4, 24 clocks per click, 8 32nd notes per quarter
      -- C major key signature (no sharps/flats)
      keySigEvent = MidiEvent (MidiTime 0) (MetaEvent (MIDI.KeySignature 0 0))  -- 0 sharps/flats, major scale
      -- Track name
      trackNameEvent = MidiEvent (MidiTime 0) (MetaEvent (MIDI.TrackName "Wolfgang Music"))
  in [tempoEvent, timeSigEvent, keySigEvent, trackNameEvent]