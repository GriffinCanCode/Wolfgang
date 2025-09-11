import Test.Hspec
import qualified Wolfgang.BasicTests
import qualified Wolfgang.MIDI.ReaderSpec
import qualified Wolfgang.MidiTestSuite
import qualified Wolfgang.PropertyTests

main :: IO ()
main = hspec $ do
  Wolfgang.BasicTests.spec
  Wolfgang.MIDI.ReaderSpec.spec
  Wolfgang.MidiTestSuite.spec
  Wolfgang.PropertyTests.spec