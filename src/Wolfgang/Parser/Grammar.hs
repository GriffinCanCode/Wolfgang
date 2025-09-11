{-|
Module      : Wolfgang.Parser.Grammar
Description : Centralized Amadeus grammar text and reserved keywords
Copyright   : (c) 2025 Wolfgang
License     : MIT
Maintainer  : griffin@griffin-code.com
Stability   : experimental

This module centralizes the Amadeus EBNF grammar text and keyword catalogs so
other modules (parsers, editors, tooling) can import a single source of truth.

For the full, formatted specification and examples, see docs/GRAMMAR.md.
-}

module Wolfgang.Parser.Grammar
  ( -- * Grammar Text
    amadeusGrammarEBNF
    -- * Keyword Catalogs
  , reservedKeywords
  , coreKeywords
  , directiveKeywords
  , transformKeywords
  , articulationKeywords
  , dynamicKeywords
  , durationKeywords
  , modeKeywords
  , allKeywords
  ) where


-- | Core element keywords
coreKeywords :: [String]
coreKeywords =
  [ "rest", "chord", "seq", "par", "repeat", "scale", "progression" ]

-- | Directive/score keywords
directiveKeywords :: [String]
directiveKeywords =
  [ "tempo", "timesig", "key", "part", "track", "pickup", "include" ]

-- | Transform keywords
transformKeywords :: [String]
transformKeywords =
  [ "transpose", "invert", "retrograde", "augment", "diminish"
  , "accelerando", "ritardando", "channel", "program"
  , "crescendo", "diminuendo"
  ]

-- | Articulation keywords
articulationKeywords :: [String]
articulationKeywords =
  [ "staccato", "tenuto", "accent", "marcato", "legato", "tie", "slur" ]

-- | Dynamic marking keywords
dynamicKeywords :: [String]
dynamicKeywords =
  [ "ppp", "pp", "p", "mp", "mf", "f", "ff", "fff" ]

-- | Duration keywords (including shorthand and dotted/tuplet)
durationKeywords :: [String]
durationKeywords =
  [ "whole", "half", "quarter", "eighth", "sixteenth", "thirtysecond"
  , "w", "h", "q", "e", "s", "t32"
  , "dottedWhole", "dottedHalf", "dottedQuarter", "dottedEighth"
  , "dw", "dh", "dq", "de"
  , "tuplet"
  , "tripletQuarter", "tripletEighth", "tripletSixteenth"
  ]

-- | Mode keywords
modeKeywords :: [String]
modeKeywords =
  [ "major", "minor", "dorian", "phrygian", "lydian", "mixolydian", "locrian" ]

-- | All reserved keywords (union of all categories)
reservedKeywords :: [String]
reservedKeywords =
  coreKeywords
  ++ directiveKeywords
  ++ transformKeywords
  ++ articulationKeywords
  ++ dynamicKeywords
  ++ durationKeywords
  ++ modeKeywords

-- | Alias including any future non-reserved tokens of interest
allKeywords :: [String]
allKeywords = reservedKeywords

-- | The Amadeus grammar in EBNF-style text for tooling and documentation.
-- Keep this in sync with docs/GRAMMAR.md.
amadeusGrammarEBNF :: String
amadeusGrammarEBNF = unlines
  [ "composition   = { statement } ;"
  , ""
  , "statement     = comment | include | assignment | directive | musicExpr ;"
  , "comment       = \"#\" , { anyCharExceptNewline } ;"
  , "include       = \"include\" , string ;"
  , "assignment    = identifier , \"=\" , musicExpr ;"
  , ""
  , "directive     = tempoDecl | timeSigDecl | keyDecl | partDecl | trackNameDecl | pickupDecl ;"
  , "tempoDecl     = \"tempo\" , bpm ;"
  , "timeSigDecl   = \"timesig\" , integer , \"/\" , integer ;"
  , "keyDecl       = \"key\" , pitchClass , mode ;"
  , "partDecl      = \"part\" , string , musicBlock ;"
  , "trackNameDecl = \"track\" , string ;"
  , "pickupDecl    = \"pickup\" , duration ;"
  , ""
  , "musicExpr     = atom | transform | repeatExpr | seqExpr | parExpr | barSeq ;"
  , "atom          = noteLit | restLit | chordLit | identifier | musicBlock ;"
  , "musicBlock    = \"{\" , { musicExpr , [ \",\" ] } , \"}\" ;"
  , ""
  , "noteLit       = pitch , duration , { articulation } , [ dynamic ] ;"
  , "restLit       = \"rest\" , duration ;"
  , "chordLit      = \"chord\" , \"[\" , noteList , \"]\" , duration , [ chordArtic ] , [ dynamic ] ;"
  , "noteList      = pitch , { \",\" , pitch } ;"
  , ""
  , "seqExpr       = \"seq\" , \"[\" , listOf musicExpr , \"]\" ;"
  , "parExpr       = \"par\" , \"[\" , listOf musicExpr , \"]\" ;"
  , "barSeq        = barItem , { \"|\" , barItem } ;"
  , "barItem       = listOf musicExpr ;"
  , ""
  , "repeatExpr    = \"repeat\" , integer , musicExpr ;"
  , ""
  , "transform     = ( \"transpose\" , integer , musicExpr )"
  , "              | ( \"invert\" , pitch , musicExpr )"
  , "              | ( \"retrograde\" , musicExpr )"
  , "              | ( \"augment\" , rational , musicExpr )"
  , "              | ( \"diminish\" , rational , musicExpr )"
  , "              | ( \"accelerando\" , rational , musicExpr )"
  , "              | ( \"ritardando\" , rational , musicExpr )"
  , "              | ( \"channel\" , integer , musicExpr )"
  , "              | ( \"program\" , integer , musicExpr )"
  , "              | ( \"crescendo\" , musicExpr )"
  , "              | ( \"diminuendo\" , musicExpr ) ;"
  , ""
  , "articulation  = \"staccato\" | \"tenuto\" | \"accent\" | \"marcato\" | \"legato\" | tie | slur ;"
  , "chordArtic    = articulation ;"
  , "tie           = \"tie\" ;"
  , "slur          = \"slur\" ;"
  , "dynamic       = \"ppp\" | \"pp\" | \"p\" | \"mp\" | \"mf\" | \"f\" | \"ff\" | \"fff\" ;"
  , ""
  , "duration      = namedDur | dottedDur | tupletDur | rationalDur ;"
  , "namedDur      = \"whole\" | \"half\" | \"quarter\" | \"eighth\" | \"sixteenth\" | \"thirtysecond\""
  , "              | \"w\" | \"h\" | \"q\" | \"e\" | \"s\" | \"t32\" ;"
  , "dottedDur     = \"dottedWhole\" | \"dottedHalf\" | \"dottedQuarter\" | \"dottedEighth\""
  , "              | \"dw\" | \"dh\" | \"dq\" | \"de\" ;"
  , "tupletDur     = \"tuplet\" , integer , \":\" , integer , \"[\" , listOf duration , \"]\" ;"
  , "rationalDur   = float ;"
  , ""
  , "pitch         = pitchClass , accidental? , octave ;"
  , "pitchClass    = \"C\" | \"D\" | \"E\" | \"F\" | \"G\" | \"A\" | \"B\" ;"
  , "accidental    = \"#\" | \"b\" | \"x\" | \"bb\" ;"
  , "octave        = digit , { digit } ;"
  , "mode          = \"major\" | \"minor\" | \"dorian\" | \"phrygian\" | \"lydian\" | \"mixolydian\" | \"locrian\" ;"
  , ""
  , "listOf(X)     = X , { \",\" , X } ;"
  , "identifier    = letter , { letter | digit | \"_\" } ;"
  , "string        = '\"' , { anyCharExceptQuote } , '\"' ;"
  , "bpm           = integer | float ;"
  , "integer       = digit , { digit } ;"
  , "float         = integer , \".\" , integer ;"
  , "digit         = \"0\" | \"1\" | \"2\" | \"3\" | \"4\" | \"5\" | \"6\" | \"7\" | \"8\" | \"9\" ;"
  ]


