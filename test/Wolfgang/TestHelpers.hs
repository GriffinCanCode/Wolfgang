{-|
Module      : Wolfgang.TestHelpers
Description : Helper functions and utilities for tests
Copyright   : (c) 2025 Wolfgang
License     : MIT
Stability   : experimental

Shared utilities and helper functions for Wolfgang DSL tests.
-}

module Wolfgang.TestHelpers
  ( -- * Test Music Examples
    testNote
  , testChord
  , testScale
    -- * Test Assertions
  , shouldHaveDuration
  ) where

import Test.Hspec
import Wolfgang.Core.Types
import Wolfgang.Core.Music
import Wolfgang.Core.Pitch
import Wolfgang.Core.Duration

-- | A simple test note
testNote :: Note
testNote = Note (Pitch (PitchClass 0) (Octave 4)) quarter (Velocity 80) MF

-- | A simple test chord
testChord :: Chord
testChord = Chord [testNote] quarter

-- | A simple test scale (C major)
testScale :: [PitchClass]
testScale = map PitchClass [0, 2, 4, 5, 7, 9, 11]

-- | Test helper to check music duration
shouldHaveDuration :: Music -> Duration -> Expectation
shouldHaveDuration music expectedDur = 
  musicDuration music `shouldBe` expectedDur