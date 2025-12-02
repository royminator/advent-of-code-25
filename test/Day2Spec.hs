module Day2Spec
  ( day2Spec,
  )
where

import Day2
import Test.Hspec

day2Spec :: Spec
day2Spec = do
  describe "countInvalid" $ do
    it "11 - 22, should be 33" $ do
      sumInvalid isRepTwice (Range "11" "22") `shouldBe` 33
    it "95 - 115, should be 99" $ do
      sumInvalid isRepTwice (Range "95" "115") `shouldBe` 99
    it "998 - 1012, should be 101" $ do
      sumInvalid isRepTwice (Range "998" "1012") `shouldBe` 1010
    it "1188511880 - 1188511890, should be 1188511885" $ do
      sumInvalid isRepTwice (Range "1188511880" "1188511890")
        `shouldBe` 1188511885
  describe "part1 with example input" $ do
    it "should be example output" $ do
      part1 exampleInput `shouldBe` 1227775554
  describe "isRepN" $ do
    it "should be true" $ do
      isRepN 11 `shouldBe` True
    it "should be true" $ do
      isRepN 22 `shouldBe` True
    it "should be true" $ do
      isRepN 111 `shouldBe` True
    it "should be true" $ do
      isRepN 1188511885 `shouldBe` True
    it "should be false" $ do
      isRepN 101 `shouldBe` False
    it "should be false" $ do
      isRepN 10 `shouldBe` False

exampleInput :: Day2Input
exampleInput =
  Day2Input
    [ Range "11" "22",
      Range "95" "115",
      Range "998" "1012",
      Range "1188511880" "1188511890",
      Range "222220" "222224",
      Range "1698522" "1698528",
      Range "446443" "446449",
      Range "38593856" "38593862",
      Range "565653" "565659",
      Range "824824821" "824824827",
      Range "2121212118" "2121212124"
    ]
