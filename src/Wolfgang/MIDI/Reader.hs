{-|
Module      : Wolfgang.MIDI.Reader
Description : MIDI file reader for testing and analysis
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides functionality to read and parse MIDI files back into 
a structured format for testing and verification purposes.
-}

module Wolfgang.MIDI.Reader
  ( -- * Reading MIDI Files
    readMidiFile
  , parseMidiBytes
    -- * Analysis Types
  , MidiAnalysis(..)
  , TrackAnalysis(..)
  , EventAnalysis(..)
    -- * Analysis Functions
  , analyzeTrack
  , extractNotes
  , extractTempo
  , extractTimeSignature
    -- * Verification Helpers
  , verifyNoteSequence
  , verifyChord
  , verifyTiming
  ) where

import Wolfgang.MIDI.Types
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word8, Word16, Word32)
import Data.Bits (shiftL, (.&.), (.|.))
import Data.List (sortBy, groupBy)
import Data.Ord (comparing)
import Data.Function (on)

-- | Analysis of a complete MIDI file
data MidiAnalysis = MidiAnalysis
  { analysisHeader :: MidiHeader
  , analysisNumTracks :: Int
  , analysisTrackAnalyses :: [TrackAnalysis]
  , analysisNotes :: [EventAnalysis]  -- All note events across tracks
  , analysisTotalDuration :: MidiTime
  } deriving (Show, Eq)

-- | Analysis of a single MIDI track
data TrackAnalysis = TrackAnalysis
  { trackEvents :: [MidiEvent]
  , trackNotes :: [EventAnalysis]
  , trackDuration :: MidiTime
  , trackTempo :: Maybe Word32
  , trackTimeSignature :: Maybe (Word8, Word8, Word8, Word8)
  , trackName :: Maybe String
  } deriving (Show, Eq)

-- | Analysis of a musical event (note on/off pair)
data EventAnalysis = EventAnalysis
  { eventNote :: MidiNote
  , eventChannel :: MidiChannel
  , eventStartTime :: MidiTime
  , eventDuration :: MidiTime
  , eventVelocity :: MidiVelocity
  } deriving (Show, Eq)

-- | Read and analyze a MIDI file
readMidiFile :: FilePath -> IO (Either String MidiAnalysis)
readMidiFile filepath = do
  content <- BS.readFile filepath
  return $ parseMidiBytes content

-- | Parse MIDI bytes into analysis structure
parseMidiBytes :: ByteString -> Either String MidiAnalysis
parseMidiBytes bytes = do
  (header, remainingBytes) <- parseMidiHeader bytes
  (tracks, _) <- parseTracks remainingBytes (midiTrackCount header)
  let trackAnalyses = map analyzeTrack tracks
  let allNotes = concatMap trackNotes trackAnalyses
  let totalDuration = maximum $ map trackDuration trackAnalyses
  return $ MidiAnalysis
    { analysisHeader = header
    , analysisNumTracks = length tracks
    , analysisTrackAnalyses = trackAnalyses
    , analysisNotes = allNotes
    , analysisTotalDuration = totalDuration
    }

-- | Parse MIDI header chunk
parseMidiHeader :: ByteString -> Either String (MidiHeader, ByteString)
parseMidiHeader bytes
  | BS.length bytes < 14 = Left "File too short for MIDI header"
  | otherwise = 
    let headerType = BS.take 4 bytes
        headerLength = parseWord32 $ BS.take 4 $ BS.drop 4 bytes
        format = parseWord16 $ BS.take 2 $ BS.drop 8 bytes
        numTracks = parseWord16 $ BS.take 2 $ BS.drop 10 bytes
        division = parseWord16 $ BS.take 2 $ BS.drop 12 bytes
        remaining = BS.drop 14 bytes
    in if headerType == BS.pack [0x4D, 0x54, 0x68, 0x64]  -- "MThd"
       then Right (MidiHeader format numTracks (TicksPerQuarter division), remaining)
       else Left "Invalid MIDI header"

-- | Parse multiple tracks
parseTracks :: ByteString -> Word16 -> Either String ([MidiTrack], ByteString)
parseTracks bytes 0 = Right ([], bytes)
parseTracks bytes n = do
  (track, remaining) <- parseTrack bytes
  (restTracks, finalRemaining) <- parseTracks remaining (n - 1)
  return (track : restTracks, finalRemaining)

-- | Parse a single track
parseTrack :: ByteString -> Either String (MidiTrack, ByteString)
parseTrack bytes
  | BS.length bytes < 8 = Left "Not enough bytes for track header"
  | otherwise = 
    let trackType = BS.take 4 bytes
        trackLength = fromIntegral $ parseWord32 $ BS.take 4 $ BS.drop 4 bytes
        trackData = BS.take trackLength $ BS.drop 8 bytes
        remaining = BS.drop (8 + trackLength) bytes
    in if trackType == BS.pack [0x4D, 0x54, 0x72, 0x6B]  -- "MTrk"
       then do
         events <- parseTrackEvents trackData
         return (MidiTrack events, remaining)
       else Left "Invalid track header"

-- | Parse events within a track
parseTrackEvents :: ByteString -> Either String [MidiEvent]
parseTrackEvents bytes = parseEventsWithTime bytes (MidiTime 0) []
  where
    parseEventsWithTime :: ByteString -> MidiTime -> [MidiEvent] -> Either String [MidiEvent]
    parseEventsWithTime bs currentTime acc
      | BS.null bs = Right (reverse acc)
      | otherwise = do
          (deltaTime, remaining1) <- parseVariableLength bs
          let newTime = addMidiTime currentTime (MidiTime deltaTime)
          (message, remaining2) <- parseMidiMessage remaining1
          let event = MidiEvent newTime message
          parseEventsWithTime remaining2 newTime (event : acc)

-- | Parse variable length quantity
parseVariableLength :: ByteString -> Either String (Int, ByteString)
parseVariableLength bs = parseVL bs 0 0
  where
    parseVL bytes value count
      | count >= 4 = Left "Variable length quantity too long"
      | BS.null bytes = Left "Unexpected end of variable length quantity"
      | otherwise =
        let byte = BS.head bytes
            newValue = (value `shiftL` 7) .|. fromIntegral (byte .&. 0x7F)
            rest = BS.tail bytes
        in if byte .&. 0x80 == 0
           then Right (newValue, rest)
           else parseVL rest newValue (count + 1)

-- | Parse MIDI message
parseMidiMessage :: ByteString -> Either String (MidiMessage, ByteString)
parseMidiMessage bs
  | BS.null bs = Left "Empty MIDI message"
  | otherwise =
    let statusByte = BS.head bs
        rest = BS.tail bs
    in if statusByte == 0xFF
         then parseMetaEvent rest
         else case statusByte .&. 0xF0 of
           0x90 -> parseNoteOn statusByte rest
           0x80 -> parseNoteOff statusByte rest  
           _    -> Left $ "Unsupported MIDI message: " ++ show statusByte

-- | Parse Note On message
parseNoteOn :: Word8 -> ByteString -> Either String (MidiMessage, ByteString)
parseNoteOn statusByte bs
  | BS.length bs < 2 = Left "Not enough bytes for Note On"
  | otherwise =
    let channel = MidiChannel (fromIntegral (statusByte .&. 0x0F))
        note = MidiNote (fromIntegral (BS.head bs))
        velocity = MidiVelocity (fromIntegral (BS.head $ BS.tail bs))
        remaining = BS.drop 2 bs
    in Right (NoteOn channel note velocity, remaining)

-- | Parse Note Off message  
parseNoteOff :: Word8 -> ByteString -> Either String (MidiMessage, ByteString)
parseNoteOff statusByte bs
  | BS.length bs < 2 = Left "Not enough bytes for Note Off"
  | otherwise =
    let channel = MidiChannel (fromIntegral (statusByte .&. 0x0F))
        note = MidiNote (fromIntegral (BS.head bs))
        velocity = MidiVelocity (fromIntegral (BS.head $ BS.tail bs))
        remaining = BS.drop 2 bs
    in Right (NoteOff channel note velocity, remaining)

-- | Parse Meta Event
parseMetaEvent :: ByteString -> Either String (MidiMessage, ByteString)
parseMetaEvent bs
  | BS.null bs = Left "Empty meta event"
  | otherwise =
    let metaType = BS.head bs
        rest = BS.tail bs
    in case metaType of
      0x2F -> parseEndOfTrack rest  -- End of Track
      0x51 -> parseSetTempo rest  -- Set Tempo
      0x58 -> parseTimeSignatureEvent rest  -- Time Signature
      0x03 -> parseTrackName rest  -- Track Name
      0x59 -> parseKeySignatureEvent rest  -- Key Signature
      _    -> Left $ "Unsupported meta event: " ++ show metaType

-- | Parse End Of Track meta event (expects zero-length payload)
parseEndOfTrack :: ByteString -> Either String (MidiMessage, ByteString)
parseEndOfTrack bs = do
  (len, rest1) <- parseVariableLength bs
  if len /= 0
    then Left "Invalid EndOfTrack length"
    else Right (MetaEvent EndOfTrack, rest1)

-- | Parse Set Tempo meta event
parseSetTempo :: ByteString -> Either String (MidiMessage, ByteString)
parseSetTempo bs = do
  (length, rest1) <- parseVariableLength bs
  if length /= 3
    then Left "Invalid tempo event length"
    else
      let tempo = (fromIntegral (BS.head rest1) `shiftL` 16) .|.
                  (fromIntegral (BS.head $ BS.tail rest1) `shiftL` 8) .|.
                  fromIntegral (BS.head $ BS.drop 2 rest1)
          remaining = BS.drop 3 rest1
      in Right (MetaEvent (SetTempo tempo), remaining)

-- | Parse Track Name meta event
parseTrackName :: ByteString -> Either String (MidiMessage, ByteString)
parseTrackName bs = do
  (length, rest) <- parseVariableLength bs
  let nameBytes = BS.take length rest
      name = map (toEnum . fromIntegral) (BS.unpack nameBytes)
      remaining = BS.drop length rest
  Right (MetaEvent (TrackName name), remaining)

-- | Parse Time Signature meta event (expects 4 data bytes)
parseTimeSignatureEvent :: ByteString -> Either String (MidiMessage, ByteString)
parseTimeSignatureEvent bs = do
  (len, rest1) <- parseVariableLength bs
  if len /= 4
    then Left "Invalid time signature length"
    else
      let n = BS.head rest1
          d = BS.head (BS.tail rest1)
          c = BS.head (BS.drop 2 rest1)
          b = BS.head (BS.drop 3 rest1)
          remaining = BS.drop 4 rest1
      in Right (MetaEvent (TimeSignature n d c b), remaining)

-- | Parse Key Signature meta event (expects 2 data bytes)
parseKeySignatureEvent :: ByteString -> Either String (MidiMessage, ByteString)
parseKeySignatureEvent bs = do
  (len, rest1) <- parseVariableLength bs
  if len /= 2
    then Left "Invalid key signature length"
    else
      let sfByte = BS.head rest1
          miByte = BS.head (BS.tail rest1)
          sfi = fromIntegral sfByte :: Int
          sf = if sfi >= 128 then sfi - 256 else sfi  -- convert to signed
          mi = fromIntegral miByte :: Int
          remaining = BS.drop 2 rest1
      in Right (MetaEvent (KeySignature sf mi), remaining)

-- | Analyze a MIDI track
analyzeTrack :: MidiTrack -> TrackAnalysis
analyzeTrack (MidiTrack events) =
  let notes = extractNotes events
      duration = if null events then MidiTime 0 
                 else maximum $ map midiEventTime events
      tempo = extractTempo events
      timeSig = extractTimeSignature events
      name = extractTrackName events
  in TrackAnalysis
     { trackEvents = events
     , trackNotes = notes
     , trackDuration = duration
     , trackTempo = tempo
     , trackTimeSignature = timeSig
     , trackName = name
     }

-- | Extract note on/off pairs from events
extractNotes :: [MidiEvent] -> [EventAnalysis]
extractNotes events = 
  let noteEvents = [(e, msg) | e@(MidiEvent _ msg) <- events, isNoteEvent msg]
      grouped = groupBy ((==) `on` getNoteChannel) $ sortBy (comparing (midiEventTime . fst)) noteEvents
  in concatMap extractNotesFromGroup grouped
  where
    isNoteEvent (NoteOn _ _ _) = True
    isNoteEvent (NoteOff _ _ _) = True
    isNoteEvent _ = False
    
    getNoteChannel (_, NoteOn ch _ _) = ch
    getNoteChannel (_, NoteOff ch _ _) = ch
    getNoteChannel _ = MidiChannel 0

-- | Extract notes from a group of events on the same channel
extractNotesFromGroup :: [(MidiEvent, MidiMessage)] -> [EventAnalysis]
extractNotesFromGroup events =
  let noteOns = [(time, ch, note, vel) | (MidiEvent time (NoteOn ch note vel), _) <- events]
      noteOffs = [(time, ch, note, vel) | (MidiEvent time (NoteOff ch note vel), _) <- events]
  in reverse (matchNoteOnOffs noteOns noteOffs [])

-- | Match note on/off events to create complete notes
matchNoteOnOffs :: [(MidiTime, MidiChannel, MidiNote, MidiVelocity)] 
                -> [(MidiTime, MidiChannel, MidiNote, MidiVelocity)]
                -> [EventAnalysis]
                -> [EventAnalysis]
matchNoteOnOffs [] _ acc = acc
matchNoteOnOffs ((onTime, ch, note, vel):restOns) noteOffs acc =
  case findMatchingOff note ch noteOffs of
    Just (offTime, remainingOffs) ->
      let duration = case (offTime, onTime) of
                       (MidiTime off, MidiTime on) -> MidiTime (off - on)
          noteAnalysis = EventAnalysis note ch onTime duration vel
      in matchNoteOnOffs restOns remainingOffs (noteAnalysis : acc)
    Nothing -> matchNoteOnOffs restOns noteOffs acc  -- Skip unmatched note on

-- | Find matching note off event
findMatchingOff :: MidiNote -> MidiChannel 
                -> [(MidiTime, MidiChannel, MidiNote, MidiVelocity)]
                -> Maybe (MidiTime, [(MidiTime, MidiChannel, MidiNote, MidiVelocity)])
findMatchingOff targetNote targetCh noteOffs = go [] noteOffs
  where
    go _ [] = Nothing
    go before ((time, ch, note, vel):after)
      | note == targetNote && ch == targetCh = Just (time, before ++ after)
      | otherwise = go ((time, ch, note, vel):before) after

-- | Extract tempo from events
extractTempo :: [MidiEvent] -> Maybe Word32
extractTempo events = 
  case [tempo | MidiEvent _ (MetaEvent (SetTempo tempo)) <- events] of
    (t:_) -> Just t
    [] -> Nothing

-- | Extract time signature from events  
extractTimeSignature :: [MidiEvent] -> Maybe (Word8, Word8, Word8, Word8)
extractTimeSignature events =
  case [(n,d,c,b) | MidiEvent _ (MetaEvent (TimeSignature n d c b)) <- events] of
    ((n,d,c,b):_) -> Just (n,d,c,b)
    [] -> Nothing

-- | Extract track name from events
extractTrackName :: [MidiEvent] -> Maybe String
extractTrackName events =
  case [name | MidiEvent _ (MetaEvent (TrackName name)) <- events] of
    (n:_) -> Just n
    [] -> Nothing

-- | Verify a sequence of notes matches expected
verifyNoteSequence :: [EventAnalysis] -> [(MidiNote, MidiTime)] -> Bool
verifyNoteSequence actual expected =
  let actualNotes = [(eventNote e, eventDuration e) | e <- sortBy (comparing eventStartTime) actual]
  in actualNotes == expected

-- | Verify a chord (notes played simultaneously)
verifyChord :: [EventAnalysis] -> MidiTime -> [MidiNote] -> Bool
verifyChord events time expectedNotes =
  let notesAtTime = [eventNote e | e <- events, eventStartTime e == time]
      sortedExpected = sortBy compare expectedNotes
      sortedActual = sortBy compare notesAtTime
  in sortedActual == sortedExpected

-- | Verify timing is within tolerance
verifyTiming :: MidiTime -> MidiTime -> Int -> Bool  -- actual, expected, tolerance
verifyTiming (MidiTime actual) (MidiTime expected) tolerance =
  abs (actual - expected) <= tolerance

-- | Helper functions for parsing binary data
parseWord16 :: ByteString -> Word16
parseWord16 bs = (fromIntegral (BS.head bs) `shiftL` 8) .|. fromIntegral (BS.head $ BS.tail bs)

parseWord32 :: ByteString -> Word32  
parseWord32 bs = (fromIntegral (BS.head bs) `shiftL` 24) .|.
                 (fromIntegral (BS.head $ BS.tail bs) `shiftL` 16) .|.
                 (fromIntegral (BS.head $ BS.drop 2 bs) `shiftL` 8) .|.
                 fromIntegral (BS.head $ BS.drop 3 bs)

addMidiTime :: MidiTime -> MidiTime -> MidiTime
addMidiTime (MidiTime t1) (MidiTime t2) = MidiTime (t1 + t2)
