{-|
Module      : Wolfgang.Sheet.Output
Description : Output sheet music to various formats (SVG, LilyPond, etc.)
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module provides functions for outputting compiled sheet music to
various formats including SVG for web display and LilyPond for professional
music typesetting.
-}

module Wolfgang.Sheet.Output
  ( -- * Main Output Functions
    writeSheetMusic
    , saveSheet
    , exportSheet
    -- * Format-Specific Output
    , writeToSVG
    , writeToLilyPond  
    , writeToMusicXML
    , writeToPNG
    -- * Rendering Functions
    , renderToSVG
    , renderToLilyPond
    , renderToMusicXML
    -- * Utility Functions
    , formatFilename
    , ensureDirectory
  ) where

import Wolfgang.Core.Types hiding (TimeSignature, KeySignature, Accidental(..))
import qualified Wolfgang.Core.Types as Core
import Wolfgang.Core.Music
import Wolfgang.Sheet.Types
import Wolfgang.Sheet.Compile

import System.FilePath (takeDirectory, (</>), (<.>))
import System.Directory (createDirectoryIfMissing)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Ratio (numerator, denominator)

-- | Write Wolfgang music to a sheet music file using default options
writeSheetMusic :: FilePath -> OutputFormat -> Music -> IO ()
writeSheetMusic basePath format music = 
  exportSheet basePath (defaultSheetOptions { optOutputFormat = format }) music

-- | Save music as sheet music (alias for writeSheetMusic)
saveSheet :: FilePath -> OutputFormat -> Music -> IO ()
saveSheet = writeSheetMusic

-- | Export music with custom sheet options
exportSheet :: FilePath -> SheetOptions -> Music -> IO ()
exportSheet basePath opts music = do
  ensureDirectory basePath
  let sheetMusic = compileToSheet music opts
  case optOutputFormat opts of
    SVG filepath -> writeToSVG filepath sheetMusic
    LilyPond filepath -> writeToLilyPond filepath sheetMusic
    MusicXML filepath -> writeToMusicXML filepath sheetMusic
    PNG filepath -> writeToPNG filepath sheetMusic

-- | Write sheet music to SVG format
writeToSVG :: FilePath -> SheetMusic -> IO ()
writeToSVG filepath sheetMusic = do
  let svgContent = renderToSVG sheetMusic
  writeFile filepath svgContent

-- | Write sheet music to LilyPond format  
writeToLilyPond :: FilePath -> SheetMusic -> IO ()
writeToLilyPond filepath sheetMusic = do
  let lilyPondContent = renderToLilyPond sheetMusic
  writeFile filepath lilyPondContent

-- | Write sheet music to MusicXML format
writeToMusicXML :: FilePath -> SheetMusic -> IO ()
writeToMusicXML filepath sheetMusic = do
  let xmlContent = renderToMusicXML sheetMusic
  writeFile filepath xmlContent

-- | Write sheet music to PNG (requires external LilyPond/conversion)
writeToPNG :: FilePath -> SheetMusic -> IO ()
writeToPNG filepath sheetMusic = do
  -- For now, write to LilyPond and mention conversion needed
  let lyFilepath = filepath <.> "ly"  
  writeToLilyPond lyFilepath sheetMusic
  putStrLn $ "LilyPond file written to " ++ lyFilepath
  putStrLn $ "To convert to PNG, run: lilypond --png " ++ lyFilepath

-- | Render sheet music to SVG string
renderToSVG :: SheetMusic -> String
renderToSVG sheetMusic = unlines
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
  , "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"800\" height=\"600\">"
  , "  <!-- Sheet Music SVG Output -->"
  , renderSheetHeader sheetMusic
  , renderPages sheetMusic
  , "</svg>"
  ]

-- | Render sheet music header information
renderSheetHeader :: SheetMusic -> String
renderSheetHeader sheet = unlines $ catMaybes
  [ fmap (\title -> "  <text x=\"400\" y=\"30\" text-anchor=\"middle\" font-size=\"24\" font-weight=\"bold\">" ++ title ++ "</text>") (sheetTitle sheet)
  , fmap (\composer -> "  <text x=\"700\" y=\"50\" text-anchor=\"end\" font-size=\"14\">" ++ composer ++ "</text>") (sheetComposer sheet)
  ]

-- | Render all pages to SVG
renderPages :: SheetMusic -> String
renderPages sheet = 
  let pages = sheetPages sheet
  in unlines $ map renderPageToSVG pages

-- | Render a single page to SVG
renderPageToSVG :: SheetPage -> String  
renderPageToSVG page = unlines
  [ "  <g id=\"page-" ++ show (pageNumber page) ++ "\">"
  , renderStaffSystems (pageSystems page)
  , "  </g>"
  ]

-- | Render staff systems to SVG
renderStaffSystems :: [StaffSystem] -> String
renderStaffSystems systems = 
  let renderedSystems = zipWith renderStaffSystemToSVG [1..] systems
  in unlines renderedSystems

-- | Render a staff system to SVG
renderStaffSystemToSVG :: Int -> StaffSystem -> String
renderStaffSystemToSVG systemNum staffSystem = 
  let yOffset = 80 + (systemNum - 1) * 120  -- Space systems vertically
      staves = systemStaves staffSystem
  in unlines
     [ "    <g id=\"system-" ++ show systemNum ++ "\">"
     , renderStaves yOffset staves
     , "    </g>"
     ]

-- | Render staves to SVG
renderStaves :: Int -> [Staff] -> String
renderStaves yOffset staves =
  let renderedStaves = zipWith (\staffNum staff -> renderStaffToSVG (yOffset + staffNum * 60) staff) [0..] staves
  in unlines renderedStaves

-- | Render a single staff to SVG
renderStaffToSVG :: Int -> Staff -> String
renderStaffToSVG yOffset staff = unlines
  [ "      <!-- Staff lines -->"
  , renderStaffLines yOffset
  , "      <!-- Clef -->"
  , renderClef yOffset (staffClef staff)
  , "      <!-- Measures -->"
  , renderMeasures yOffset (staffMeasures staff)
  ]

-- | Render the five staff lines
renderStaffLines :: Int -> String
renderStaffLines yOffset = unlines
  [ "      <g stroke=\"black\" stroke-width=\"1\">"
  , unlines [line i | i <- [0..4]]
  , "      </g>"
  ]
  where
    line i = "        <line x1=\"50\" y1=\"" ++ show (yOffset + i * 10) ++ 
             "\" x2=\"750\" y2=\"" ++ show (yOffset + i * 10) ++ "\"/>"

-- | Render clef symbol  
renderClef :: Int -> Clef -> String
renderClef yOffset clef = 
  let clefSymbol = case clef of
        TrebleClef -> "𝄞"  -- Unicode treble clef
        BassClef -> "𝄢"    -- Unicode bass clef
        AltoClef -> "𝄡"    -- Unicode alto clef
        TenorClef -> "𝄡"   -- Unicode alto clef (positioned differently)
        PercussionClef -> "𝄥" -- Unicode percussion clef
      yPos = yOffset + 20  -- Center on staff
  in "      <text x=\"70\" y=\"" ++ show yPos ++ 
     "\" font-family=\"serif\" font-size=\"32\">" ++ clefSymbol ++ "</text>"

-- | Render measures
renderMeasures :: Int -> [Measure] -> String
renderMeasures yOffset measures =
  let xStart = 100  -- Start after clef
      measureWidth = 120
      renderedMeasures = zipWith (\i measure -> 
                          renderMeasureToSVG (xStart + i * measureWidth) yOffset measure) 
                        [0..] measures
  in unlines renderedMeasures

-- | Render a single measure
renderMeasureToSVG :: Int -> Int -> Measure -> String
renderMeasureToSVG xOffset yOffset measure = unlines
  [ "      <g id=\"measure\">"
  , renderNotationElements xOffset yOffset (measureElements measure)
  , maybe "" (\b -> renderBarlines xOffset yOffset [b]) (measureBarline measure)
  , "      </g>"
  ]

-- | Render notation elements
renderNotationElements :: Int -> Int -> [NotationElement] -> String  
renderNotationElements xOffset yOffset elements =
  let spacing = 20  -- Space between elements
      renderedElements = zipWith (\i element ->
                        renderNotationElement (xOffset + i * spacing) yOffset element)
                        [0..] elements
  in unlines renderedElements

-- | Render a single notation element
renderNotationElement :: Int -> Int -> NotationElement -> String
renderNotationElement xOffset yOffset element = case element of
  NotatedNote { notePosition = pos, noteHead = nh, noteStem = stem, noteAccidental = accidental } ->
    let yPos = yOffset + staffPositionToY pos
        noteSymbol = noteHeadToSymbol nh
        stemSvg = maybe "" (renderStem xOffset yPos) stem
        accidentalSvg = maybe "" (renderAccidental (xOffset - 10) yPos) accidental
    in unlines
       [ accidentalSvg
       , "        <text x=\"" ++ show xOffset ++ "\" y=\"" ++ show yPos ++ 
         "\" font-family=\"serif\" font-size=\"20\">" ++ noteSymbol ++ "</text>"
       , stemSvg
       ]
  NotatedRest { restSymbol = rs } ->
    let yPos = yOffset + staffPositionToY (OnLine (StaffLine 3))
        restSym = restSymbolToSymbol rs
    in "        <text x=\"" ++ show xOffset ++ "\" y=\"" ++ show yPos ++
       "\" font-family=\"serif\" font-size=\"20\">" ++ restSym ++ "</text>"
  NotatedChord notes ->
    renderNotationElements xOffset yOffset notes

-- | Convert staff position to Y coordinate
staffPositionToY :: StaffPosition -> Int
staffPositionToY pos = case pos of
  OnLine (StaffLine n) -> (5 - n) * 10  -- Line 1 = +40, Line 5 = 0
  InSpace (StaffSpace n) -> (5 - n) * 10 - 5  -- Between lines
  Above n -> -10 * n  -- Above staff
  Below n -> 40 + 10 * n  -- Below staff

-- | Convert note head to Unicode symbol
noteHeadToSymbol :: NoteHead -> String
noteHeadToSymbol noteHead = case noteHead of
  WholeNoteHead -> "𝅝"
  HalfNoteHead -> "𝅗𝅥"  
  QuarterNoteHead -> "𝅘𝅥"
  DiamondHead -> "◇"
  XHead -> "✕"

-- | Convert rest symbol to Unicode
restSymbolToSymbol :: RestSymbol -> String
restSymbolToSymbol restSym = case restSym of
  WholeRest -> "𝄻"
  HalfRest -> "𝄼"
  QuarterRest -> "𝄽"
  EighthRest -> "𝄾"
  SixteenthRest -> "𝄿"
  ThirtySecondRest -> "𝅀"

-- | Render stem
renderStem :: Int -> Int -> Stem -> String
renderStem xOffset yPos stem =
  let stemX = xOffset + 8  -- Offset from note head
      stemHeight = 25
      (y1, y2) = case stemDirection stem of
        StemUp -> (yPos, yPos - stemHeight)
        StemDown -> (yPos, yPos + stemHeight)
  in "        <line x1=\"" ++ show stemX ++ "\" y1=\"" ++ show y1 ++
     "\" x2=\"" ++ show stemX ++ "\" y2=\"" ++ show y2 ++ 
     "\" stroke=\"black\" stroke-width=\"1\"/>"

-- | Render accidental
renderAccidental :: Int -> Int -> AccidentalSymbol -> String
renderAccidental xOffset yPos accidental =
  let symbol = case accidental of
        Sharp -> "♯"
        Flat -> "♭"
        Natural -> "♮"
        DoubleSharp -> "𝄪"
        DoubleFlat -> "𝄫"
  in "        <text x=\"" ++ show xOffset ++ "\" y=\"" ++ show yPos ++
     "\" font-family=\"serif\" font-size=\"16\">" ++ symbol ++ "</text>"

-- | Render barlines
renderBarlines :: Int -> Int -> [Barline] -> String
renderBarlines xOffset yOffset barlines =
  unlines $ map (renderBarline xOffset yOffset) barlines

-- | Render a single barline
renderBarline :: Int -> Int -> Barline -> String
renderBarline xOffset yOffset barline =
  let x = xOffset + 100  -- At end of measure
  in "        <line x1=\"" ++ show x ++ "\" y1=\"" ++ show yOffset ++
     "\" x2=\"" ++ show x ++ "\" y2=\"" ++ show (yOffset + 40) ++
     "\" stroke=\"black\" stroke-width=\"1\"/>"

-- | Render sheet music to LilyPond format
renderToLilyPond :: SheetMusic -> String
renderToLilyPond sheet = unlines
  [ "\\version \"2.24.0\""
  , ""
  , renderLilyPondHeader sheet
  , ""
  , "{"
  , renderLilyPondMusic sheet
  , "}"
  ]

-- | Render LilyPond header
renderLilyPondHeader :: SheetMusic -> String
renderLilyPondHeader sheet = unlines
  [ "\\header {"
  , maybe "" (\title -> "  title = \"" ++ title ++ "\"") (sheetTitle sheet)
  , maybe "" (\composer -> "  composer = \"" ++ composer ++ "\"") (sheetComposer sheet)
  , "}"
  ]

-- | Render LilyPond music content
renderLilyPondMusic :: SheetMusic -> String
renderLilyPondMusic sheet =
  let pages = sheetPages sheet
      systems = concatMap pageSystems pages
      staves = concatMap systemStaves systems
  in case staves of
    [staff] -> renderStaffToLilyPond staff
    _ -> "% Multi-staff system (simplified)\n" ++ 
         intercalate "\n" (map renderStaffToLilyPond staves)

-- | Render a staff to LilyPond
renderStaffToLilyPond :: Staff -> String
renderStaffToLilyPond staff = 
  let clefString = clefToLilyPond (staffClef staff)
      measures = staffMeasures staff  
      notes = concatMap measureToLilyPond measures
  in "  " ++ clefString ++ " " ++ notes

-- | Convert clef to LilyPond syntax
clefToLilyPond :: Clef -> String
clefToLilyPond clef = case clef of
  TrebleClef -> "\\clef treble"
  BassClef -> "\\clef bass"
  AltoClef -> "\\clef alto"
  TenorClef -> "\\clef tenor"
  PercussionClef -> "\\clef percussion"

-- | Convert measure to LilyPond notation
measureToLilyPond :: Measure -> String
measureToLilyPond measure = 
  let elements = measureElements measure
      lilyPondElements = map elementToLilyPond elements
  in unwords lilyPondElements ++ " |"

-- | Convert notation element to LilyPond
elementToLilyPond :: NotationElement -> String
elementToLilyPond element = case element of
  NotatedNote {} ->
    -- Simplified note conversion
    "c4"  -- Placeholder
  NotatedRest {} ->
    "r4"  -- Placeholder rest
  NotatedChord _ ->
    "<c e g>4"  -- Placeholder chord

-- | Render sheet music to MusicXML format (simplified)
renderToMusicXML :: SheetMusic -> String
renderToMusicXML sheet = unlines
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
  , "<!DOCTYPE score-partwise PUBLIC"
  , "    \"-//Recordare//DTD MusicXML 3.1 Partwise//EN\""
  , "    \"http://www.musicxml.org/dtds/partwise.dtd\">"
  , "<score-partwise version=\"3.1\">"
  , renderMusicXMLHeader sheet
  , renderMusicXMLParts sheet
  , "</score-partwise>"
  ]

-- | Render MusicXML header
renderMusicXMLHeader :: SheetMusic -> String
renderMusicXMLHeader sheet = unlines
  [ "  <work>"
  , maybe "" (\title -> "    <work-title>" ++ title ++ "</work-title>") (sheetTitle sheet)
  , "  </work>"
  , "  <identification>"
  , maybe "" (\composer -> "    <creator type=\"composer\">" ++ composer ++ "</creator>") (sheetComposer sheet)
  , "  </identification>"
  ]

-- | Render MusicXML parts (simplified)
renderMusicXMLParts :: SheetMusic -> String
renderMusicXMLParts sheet = unlines
  [ "  <part-list>"
  , "    <score-part id=\"P1\">"
  , "      <part-name>Piano</part-name>"
  , "    </score-part>"
  , "  </part-list>"
  , "  <part id=\"P1\">"
  , "    <!-- Measures would go here -->"
  , "    <measure number=\"1\">"
  , "      <note><pitch><step>C</step><octave>4</octave></pitch><duration>1</duration></note>"
  , "    </measure>"
  , "  </part>"
  ]

-- | Ensure directory exists for output file
ensureDirectory :: FilePath -> IO ()
ensureDirectory filepath = do
  let dir = takeDirectory filepath
  createDirectoryIfMissing True dir

-- | Format filename with proper extension
formatFilename :: String -> OutputFormat -> FilePath
formatFilename baseName format = case format of
  SVG _ -> baseName <.> "svg"
  LilyPond _ -> baseName <.> "ly"
  MusicXML _ -> baseName <.> "xml"
  PNG _ -> baseName <.> "png"

-- Helper function for catMaybes since it's not imported
catMaybes :: [Maybe a] -> [a]
catMaybes [] = []
catMaybes (Nothing : xs) = catMaybes xs
catMaybes (Just x : xs) = x : catMaybes xs
