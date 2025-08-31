import Test.Hspec
import qualified Wolfgang.BasicTests

main :: IO ()
main = hspec $ do
  Wolfgang.BasicTests.spec