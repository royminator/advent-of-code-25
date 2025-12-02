import Test.Hspec
import Day1Spec
import Day2Spec

main :: IO ()
main = hspec $ do 
  day1Spec
  day2Spec
