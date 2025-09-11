### Amadeus Grammar (EBNF) and Syntax Reference

This document defines the planned Amadeus language grammar in EBNF-style notation and catalogs reserved keywords and constructs. It is a superset of the currently-implemented parser to guide future development and ensure coverage for sheet-to-MIDI workflows.

Notes:
- Whitespace is insignificant except inside quoted strings.
- Lines may contain trailing comments starting with `#` and continuing to end-of-line.
- Identifiers bind with `=` to create named phrases reusable later in the file.

EBNF legend: `[]` = optional, `{}` = repeat 0..n, `|` = alternative, `"..."` = literal string.

```ebnf
composition   = { statement } ;

statement     = comment
              | include
              | assignment
              | directive
              | musicExpr
              ;

comment       = "#" , { anyCharExceptNewline } ;

include       = "include" , string ;                 # future: import other files

assignment    = identifier , "=" , musicExpr ;       # foo = seq [ C4 q, D4 q ]

directive     = tempoDecl
              | timeSigDecl
              | keyDecl
              | partDecl
              | trackNameDecl
              | pickupDecl
              ;

tempoDecl     = "tempo" , bpm ;                      # tempo 96
timeSigDecl   = "timesig" , integer , "/" , integer ; # timesig 3/4
keyDecl       = "key" , pitchClass , mode ;          # key G major
partDecl      = "part" , string , musicBlock ;       # part "Violin I" { ... }
trackNameDecl = "track" , string ;
pickupDecl    = "pickup" , duration ;                 # anacrusis

musicExpr     = atom
              | transform
              | repeatExpr
              | seqExpr
              | parExpr
              | barSeq
              | scaleDegree
              | romanChord
              | progression
              ;

atom          = noteLit
              | restLit
              | chordLit
              | scaleLit
              | identifier
              | musicBlock
              ;

musicBlock    = "{" , { musicExpr , [ "," ] } , "}" ;   # lexical block

noteLit       = pitch , duration , { articulation } , [ dynamic ] ;
restLit       = "rest" , duration ;
chordLit      = "chord" , "[" , noteList , "]" , duration , [ chordArtic ] , [ dynamic ] ;
noteList      = pitch , { "," , pitch } ;

seqExpr       = "seq" , "[" , listOf musicExpr , "]" ;
parExpr       = "par" , "[" , listOf musicExpr , "]" ;
barSeq        = barItem , { "|" , barItem } ;            # measure-delimited sequence
barItem       = listOf musicExpr ;

repeatExpr    = "repeat" , integer , musicExpr ;          # literal repeat n times

scaleLit      = "scale" , pitchClass , accidental? , mode ;  # scale C major, scale F# dorian
scaleDegree   = integer , pitchClass , accidental? , mode , duration ; # 1 C major quarter
romanChord    = romanNumeral , pitchClass , accidental? , mode , duration ; # I C major quarter
progression   = "progression" , pitchClass , accidental? , mode , progressionStr ; # progression C major I-vi-IV-V

romanNumeral  = "I" | "II" | "III" | "IV" | "V" | "VI" | "VII"
              | "i" | "ii" | "iii" | "iv" | "v" | "vi" | "vii"
              | "ii°" | "vii°" | "I°" | "i°" | "v°" ;

progressionStr = romanNumeral , { "-" , romanNumeral } ;   # Dash-separated roman numerals

transform     = ( "transpose" , integer , musicExpr )
              | ( "invert" , pitch , musicExpr )
              | ( "retrograde" , musicExpr )
              | ( "augment" , rational , musicExpr )
              | ( "diminish" , rational , musicExpr )
              | ( "accelerando" , rational , musicExpr )  # faster
              | ( "ritardando" , rational , musicExpr )   # slower
              | ( "channel" , integer , musicExpr )
              | ( "program" , integer , musicExpr )
              | ( "crescendo" , musicExpr )
              | ( "diminuendo" , musicExpr )
              ;

articulation  = "staccato" | "tenuto" | "accent" | "marcato" | "legato" | tie | slur ;
chordArtic    = articulation ;
tie           = "tie" ;
slur          = "slur" ;

dynamic       = "ppp" | "pp" | "p" | "mp" | "mf" | "f" | "ff" | "fff" ;

duration      = namedDur | dottedDur | tupletDur | rationalDur ;

namedDur      = "whole" | "half" | "quarter" | "eighth" | "sixteenth" | "thirtysecond"
              | "w" | "h" | "q" | "e" | "s" | "t32" ;

dottedDur     = "dottedWhole" | "dottedHalf" | "dottedQuarter" | "dottedEighth"
              | "dw" | "dh" | "dq" | "de" ;

tupletDur     = "tuplet" , integer , ":" , integer , "[" , listOf duration , "]" ;

rationalDur   = float ;                                 # arbitrary beat-based duration

pitch         = pitchClass , accidental? , octave ;
pitchClass    = "C" | "D" | "E" | "F" | "G" | "A" | "B" ;
accidental    = "#" | "b" | "x" | "bb" ;                  # sharp, flat, double-sharp, double-flat
octave        = digit , { digit } ;

mode          = "major" | "minor" | "dorian" | "phrygian" | "lydian" | "mixolydian" | "locrian" ;

listOf(X)     = X , { "," , X } ;

identifier    = letter , { letter | digit | "_" } ;
string        = '"' , { anyCharExceptQuote } , '"' ;
bpm           = integer | float ;
integer       = digit , { digit } ;
float         = integer , "." , integer ;
digit         = "0" | "1" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9" ;
```

Planned navigation/repeats (future extension, not yet parsed):
- `DC al fine`, `DS al coda`, `coda`, `to coda`, `fine`, numbered endings (`ending 1 { ... }`, `ending 2 { ... }`).


Reserved keywords (by category):

- Core elements: `rest`, `chord`, `seq`, `par`, `repeat`.
- Transforms: `transpose`, `invert`, `retrograde`, `augment`, `diminish`, `accelerando`, `ritardando`, `channel`, `program`.
- Directives/Score: `tempo`, `timesig`, `key`, `part`, `track`, `pickup`, `include`.
- Articulation: `staccato`, `tenuto`, `accent`, `marcato`, `legato`, `tie`, `slur`.
- Dynamics: `ppp`, `pp`, `p`, `mp`, `mf`, `f`, `ff`, `fff`, `crescendo`, `diminuendo`.
- Durations: `whole`, `half`, `quarter`, `eighth`, `sixteenth`, `thirtysecond`, `w`, `h`, `q`, `e`, `s`, `t32`, `dottedWhole`, `dottedHalf`, `dottedQuarter`, `dottedEighth`, `dw`, `dh`, `dq`, `de`, `tuplet`.
- Modes: `major`, `minor`, `dorian`, `phrygian`, `lydian`, `mixolydian`, `locrian`.


Examples

```text
# Metadata
tempo 96
timesig 3/4
key G major

# Simple theme with bars
theme = C4 q | D4 q | E4 q | G4 q

# Harmony and instrumentation
violin1 = part "Violin I" { program 40 theme }
violin2 = part "Violin II" { program 41 transpose -12 theme }
cello   = part "Cello"    { program 42 transpose -24 seq [ G3 h, D3 h ] }

# Parallel score and crescendo
score = par [ crescendo violin1, violin2, cello ]

# Export
score
```


