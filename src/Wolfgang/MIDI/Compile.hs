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

import Wolfgang.Core.Types hiding (TimeSignature, KeySignature)
import qualified Wolfgang.Core.Types as Core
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
  let tracks = compileToMultiTrack opts music
      numTracks = length tracks
      format = if numTracks == 1 then 0 else 1  -- Format 0 for single track, Format 1 for multiple
      header = MidiHeader format (fromIntegral numTracks) (optTicksPerQuarter opts)
  in MidiFile header tracks

-- | Compile Wolfgang music to multiple MIDI tracks based on channels
compileToMultiTrack :: CompileOptions -> Music -> [MidiTrack]
compileToMultiTrack opts music = 
  let channelTracks = analyzeChannels music
      defaultChannel = optDefaultChannel opts
  in if null channelTracks || (length channelTracks == 1 && fst (head channelTracks) == defaultChannel)
     then [compileToTrack opts music]  -- Single track if no special channels
     else map (compileChannelToTrack opts) channelTracks

-- | Analyze music to extract separate channels
analyzeChannels :: Music -> [(Channel, Music)]
analyzeChannels music = 
  let channelMap = extractChannels music
  in if null channelMap
     then [(Channel 0, music)]  -- Default to channel 0 if no channels specified
     else channelMap

-- | Extract channel assignments from music
extractChannels :: Music -> [(Channel, Music)]
extractChannels music = case music of
  Transform (SetChannel chan) m -> [(chan, m)]
  Par m1 m2 -> extractChannels m1 ++ extractChannels m2
  Seq m1 m2 -> extractChannels m1 ++ extractChannels m2
  _ -> []

-- | Compile a specific channel's music to a track
compileChannelToTrack :: CompileOptions -> (Channel, Music) -> MidiTrack
compileChannelToTrack opts (channel, music) =
  let optsWithChannel = opts { optDefaultChannel = channel }
      events = compile optsWithChannel music
      sortedEvents = sortBy (comparing midiEventTime) events
      metaEvents = createMetaEvents optsWithChannel
      endEvent = MidiEvent (MidiTime (getDurationTicks optsWithChannel music)) (MetaEvent EndOfTrack)
      allEvents = metaEvents ++ sortedEvents ++ [endEvent]
  in MidiTrack allEvents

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
    
  SetChannel chan ->
    -- Change channel for subsequent events
    let optsWithChannel = opts { optDefaultChannel = chan }
    in compileMusic optsWithChannel startTime music
    
  SetProgram (Program prog) ->
    -- Add program change event and continue with compilation
    let Channel chan = optDefaultChannel opts
        midiChan = MidiChannel chan
        programEvent = MidiEvent startTime (ProgramChange midiChan (MidiProgram (fromIntegral prog)))
        musicEvents = compileMusic opts startTime music
    in programEvent : musicEvents
    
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
      
      -- Configurable time signature (defaults to 4/4)
      timeSigEvent = case optTimeSignature opts of
        Just (Core.TimeSignature num den) -> 
          let denomPower = round (logBase 2 (fromIntegral den)) -- Convert denominator to power of 2
          in MidiEvent (MidiTime 0) (MetaEvent (MIDI.TimeSignature (fromIntegral num) (fromIntegral denomPower) 24 8))
        Nothing -> 
          MidiEvent (MidiTime 0) (MetaEvent (MIDI.TimeSignature 4 2 24 8))  -- Default 4/4
      
      -- Configurable key signature (defaults to C major)
      keySigEvent = case optKeySignature opts of
        Just (Core.KeySignature root mode) ->
          let (sharpsFlats, majorMinor) = keySignatureToMidi root mode
          in MidiEvent (MidiTime 0) (MetaEvent (MIDI.KeySignature sharpsFlats majorMinor))
        Nothing ->
          MidiEvent (MidiTime 0) (MetaEvent (MIDI.KeySignature 0 0))  -- Default C major
      
      -- Configurable track name
      trackNameEvent = MidiEvent (MidiTime 0) (MetaEvent (MIDI.TrackName (optTrackName opts)))
      
  in [tempoEvent, timeSigEvent, keySigEvent, trackNameEvent]

-- | Convert Wolfgang key signature to MIDI format
keySignatureToMidi :: PitchClass -> Mode -> (Int, Int)
keySignatureToMidi root mode = 
  let sharpsFlats = case (root, mode) of
        -- Major keys
        (PitchClass 0, Major) -> 0   -- C major: no sharps/flats
        (PitchClass 7, Major) -> 1   -- G major: 1 sharp
        (PitchClass 2, Major) -> 2   -- D major: 2 sharps
        (PitchClass 9, Major) -> 3   -- A major: 3 sharps
        (PitchClass 4, Major) -> 4   -- E major: 4 sharps
        (PitchClass 11, Major) -> 5  -- B major: 5 sharps
        (PitchClass 6, Major) -> 6   -- F# major: 6 sharps
        (PitchClass 1, Major) -> 7   -- C# major: 7 sharps
        (PitchClass 5, Major) -> (-1) -- F major: 1 flat
        (PitchClass 10, Major) -> (-2) -- Bb major: 2 flats
        (PitchClass 3, Major) -> (-3) -- Eb major: 3 flats
        (PitchClass 8, Major) -> (-4) -- Ab major: 4 flats
        
        -- Minor keys (relative to major)
        (PitchClass 9, Minor) -> 0   -- A minor: no sharps/flats
        (PitchClass 4, Minor) -> 1   -- E minor: 1 sharp
        (PitchClass 11, Minor) -> 2  -- B minor: 2 sharps
        (PitchClass 6, Minor) -> 3   -- F# minor: 3 sharps
        (PitchClass 1, Minor) -> 4   -- C# minor: 4 sharps
        (PitchClass 8, Minor) -> 5   -- G# minor: 5 sharps
        (PitchClass 3, Minor) -> 6   -- D# minor: 6 sharps
        (PitchClass 10, Minor) -> 7  -- A# minor: 7 sharps
        (PitchClass 2, Minor) -> (-1) -- D minor: 1 flat
        (PitchClass 7, Minor) -> (-2) -- G minor: 2 flats
        (PitchClass 0, Minor) -> (-3) -- C minor: 3 flats
        (PitchClass 5, Minor) -> (-4) -- F minor: 4 flats
        
        _ -> 0  -- Default to no accidentals
        
      majorMinor = case mode of
        Major -> 0
        Minor -> 1
        _ -> 0  -- Default to major for modes
        
  in (sharpsFlats, majorMinor)