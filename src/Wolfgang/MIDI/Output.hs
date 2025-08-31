{-|
Module      : Wolfgang.MIDI.Output
Description : MIDI file output using the standard midi library
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides functions for outputting compiled MIDI to files
using the standard Haskell midi library.
-}

module Wolfgang.MIDI.Output
  ( -- * File Output
    writeMidiFile
  , saveMidi
  , exportMidi
  , convertToMidiBytes
  ) where

import Wolfgang.Core.Types hiding (MidiNote)
import Wolfgang.Core.Music
import Wolfgang.MIDI.Types
import Wolfgang.MIDI.Compile

import Data.Word (Word8, Word16, Word32)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.List (foldl')

-- | Write Wolfgang music to a MIDI file using default options
writeMidiFile :: FilePath -> Music -> IO ()
writeMidiFile filepath music = exportMidi filepath defaultCompileOptions music

-- | Save music as MIDI (alias for writeMidiFile)
saveMidi :: FilePath -> Music -> IO ()
saveMidi = writeMidiFile

-- | Export music with custom compilation options
exportMidi :: FilePath -> CompileOptions -> Music -> IO ()
exportMidi filepath opts music = do
  -- Convert Wolfgang music to our internal MIDI format
  let wolfgangMidiFile = compileToMidiFile opts music
  -- Convert to raw MIDI bytes
  let midiBytes = convertToMidiBytes wolfgangMidiFile
  BS.writeFile filepath midiBytes

-- | Convert Wolfgang MIDI format to raw MIDI bytes
convertToMidiBytes :: MidiFile -> ByteString
convertToMidiBytes (MidiFile header tracks) =
  let headerBytes = encodeMidiHeader header (length tracks)
      trackBytes = BS.concat $ map encodeMidiTrack tracks
  in BS.concat [headerBytes, trackBytes]

-- | Encode MIDI header chunk
encodeMidiHeader :: MidiHeader -> Int -> ByteString
encodeMidiHeader header numTracks =
  let TicksPerQuarter division = midiDivision header
      headerChunk = BS.concat
        [ BS8.pack "MThd"           -- Header chunk type
        , encodeWord32 6            -- Header data length
        , encodeWord16 (midiFormat header)  -- Format type
        , encodeWord16 (fromIntegral numTracks)  -- Number of tracks
        , encodeWord16 division     -- Time division
        ]
  in headerChunk

-- | Encode MIDI track chunk
encodeMidiTrack :: MidiTrack -> ByteString
encodeMidiTrack (MidiTrack events) =
  let eventBytes = BS.concat $ map encodeMidiEvent $ convertToRelativeTime events
      trackChunk = BS.concat
        [ BS8.pack "MTrk"           -- Track chunk type
        , encodeWord32 (fromIntegral $ BS.length eventBytes)  -- Track data length
        , eventBytes
        ]
  in trackChunk

-- | Convert events to relative timing (delta time)
convertToRelativeTime :: [MidiEvent] -> [MidiEvent]
convertToRelativeTime [] = []
convertToRelativeTime events@(firstEvent:_) = 
  let sortedEvents = events  -- Assume already sorted
  in zipWith subtractTime (MidiEvent (MidiTime 0) (MetaEvent Wolfgang.MIDI.Types.EndOfTrack) : sortedEvents) sortedEvents
  where
    subtractTime (MidiEvent (MidiTime prevTime) _) (MidiEvent (MidiTime currentTime) msg) = 
      MidiEvent (MidiTime (currentTime - prevTime)) msg

-- | Encode a single MIDI event
encodeMidiEvent :: MidiEvent -> ByteString
encodeMidiEvent (MidiEvent (MidiTime deltaTime) message) =
  let deltaBytes = encodeVariableLength (fromIntegral deltaTime)
      messageBytes = encodeMidiMessage message
  in BS.concat [deltaBytes, messageBytes]

-- | Encode a MIDI message
encodeMidiMessage :: MidiMessage -> ByteString
encodeMidiMessage msg = case msg of
  NoteOn (MidiChannel ch) (MidiNote note) (MidiVelocity vel) ->
    BS.pack [0x90 .|. fromIntegral ch, fromIntegral note, fromIntegral vel]
  
  NoteOff (MidiChannel ch) (MidiNote note) (MidiVelocity vel) ->
    BS.pack [0x80 .|. fromIntegral ch, fromIntegral note, fromIntegral vel]
  
  ControlChange (MidiChannel ch) (MidiController ctrl) value ->
    BS.pack [0xB0 .|. fromIntegral ch, fromIntegral ctrl, value]
  
  ProgramChange (MidiChannel ch) (MidiProgram prog) ->
    BS.pack [0xC0 .|. fromIntegral ch, fromIntegral prog]
  
  PitchBend (MidiChannel ch) value ->
    let bendValue = value + 8192  -- Convert from -8192..8191 to 0..16383
        lsb = fromIntegral (bendValue .&. 0x7F)
        msb = fromIntegral ((bendValue `shiftR` 7) .&. 0x7F)
    in BS.pack [0xE0 .|. fromIntegral ch, lsb, msb]
  
  ChannelPressure (MidiChannel ch) pressure ->
    BS.pack [0xD0 .|. fromIntegral ch, pressure]
  
  PolyPressure (MidiChannel ch) (MidiNote note) pressure ->
    BS.pack [0xA0 .|. fromIntegral ch, fromIntegral note, pressure]
  
  MetaEvent metaMsg -> encodeMetaEvent metaMsg
  
  SystemExclusive sysexData ->
    let dataBytes = BS.pack sysexData
    in BS.concat [BS.pack [0xF0], dataBytes, BS.pack [0xF7]]
  
  _ -> BS.empty  -- Skip unknown events

-- | Encode a meta event
encodeMetaEvent :: MetaMessage -> ByteString
encodeMetaEvent meta = case meta of
  Wolfgang.MIDI.Types.SetTempo tempo ->
    let tempoBytes = BS.pack [fromIntegral (tempo `shiftR` 16), 
                             fromIntegral ((tempo `shiftR` 8) .&. 0xFF), 
                             fromIntegral (tempo .&. 0xFF)]
    in BS.concat [BS.pack [0xFF, 0x51, 0x03], tempoBytes]
  
  Wolfgang.MIDI.Types.TimeSignature num den clocks thirtySeconds ->
    BS.concat [BS.pack [0xFF, 0x58, 0x04], BS.pack [num, den, clocks, thirtySeconds]]
  
  Wolfgang.MIDI.Types.KeySignature sharpsFlats majorMinor ->
    let sfByte = fromIntegral $ if sharpsFlats >= 0 then sharpsFlats else 256 + sharpsFlats
        mmByte = fromIntegral majorMinor
    in BS.concat [BS.pack [0xFF, 0x59, 0x02], BS.pack [sfByte, mmByte]]
  
  Wolfgang.MIDI.Types.TrackName name ->
    let nameBytes = BS8.pack name
    in BS.concat [BS.pack [0xFF, 0x03], encodeVariableLength (fromIntegral $ BS.length nameBytes), nameBytes]
  
  Wolfgang.MIDI.Types.InstrumentName name ->
    let nameBytes = BS8.pack name
    in BS.concat [BS.pack [0xFF, 0x04], encodeVariableLength (fromIntegral $ BS.length nameBytes), nameBytes]
  
  Wolfgang.MIDI.Types.Marker text ->
    let textBytes = BS8.pack text
    in BS.concat [BS.pack [0xFF, 0x06], encodeVariableLength (fromIntegral $ BS.length textBytes), textBytes]
  
  Wolfgang.MIDI.Types.CuePoint text ->
    let textBytes = BS8.pack text
    in BS.concat [BS.pack [0xFF, 0x07], encodeVariableLength (fromIntegral $ BS.length textBytes), textBytes]
  
  Wolfgang.MIDI.Types.EndOfTrack ->
    BS.pack [0xFF, 0x2F, 0x00]

-- | Encode variable-length quantity (MIDI delta time format)
encodeVariableLength :: Int -> ByteString
encodeVariableLength n
  | n < 0x80 = BS.pack [fromIntegral n]
  | n < 0x4000 = BS.pack [fromIntegral (0x80 .|. (n `shiftR` 7)), fromIntegral (n .&. 0x7F)]
  | n < 0x200000 = BS.pack [fromIntegral (0x80 .|. (n `shiftR` 14)), 
                           fromIntegral (0x80 .|. ((n `shiftR` 7) .&. 0x7F)), 
                           fromIntegral (n .&. 0x7F)]
  | otherwise = BS.pack [fromIntegral (0x80 .|. (n `shiftR` 21)), 
                        fromIntegral (0x80 .|. ((n `shiftR` 14) .&. 0x7F)), 
                        fromIntegral (0x80 .|. ((n `shiftR` 7) .&. 0x7F)), 
                        fromIntegral (n .&. 0x7F)]

-- | Encode 16-bit word as big-endian
encodeWord16 :: Word16 -> ByteString
encodeWord16 w = BS.pack [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xFF)]

-- | Encode 32-bit word as big-endian
encodeWord32 :: Word32 -> ByteString
encodeWord32 w = BS.pack [fromIntegral (w `shiftR` 24), 
                          fromIntegral ((w `shiftR` 16) .&. 0xFF),
                          fromIntegral ((w `shiftR` 8) .&. 0xFF), 
                          fromIntegral (w .&. 0xFF)]