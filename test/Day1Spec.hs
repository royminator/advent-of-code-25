module Day1Spec
  ( day1Spec,
  )
where

import Day1
import Test.Hspec

day1Spec :: Spec
day1Spec = do
  describe "part 1 with example input" $ do
    it "should give example result" $ do
      part1 exampleInput `shouldBe` 3
  describe "part 2 with example input" $ do
    it "should give example result" $ do
      part2 exampleInput `shouldBe` 6
  describe "countZero" $ do
    it "should increment" $ do
      countZero (RotationState 5 0) (Rotation L 5)
        `shouldBe` RotationState 0 1
    it "should increment" $ do
      countZero (RotationState 70 0) (Rotation R 30)
        `shouldBe` RotationState 0 1
    it "should increment" $ do
      countZero (RotationState 6 1) (Rotation L 106)
        `shouldBe` RotationState 0 2
    it "should not increment" $ do
      countZero (RotationState 16 1) (Rotation R 84)
        `shouldBe` RotationState 0 2
  describe "countPasses" $ do
    it "should increment" $ do
      countPasses (RotationState 50 0) (Rotation L 68)
        `shouldBe` RotationState 82 1
    it "should not increment" $ do
      countPasses (RotationState 82 1) (Rotation L 30)
        `shouldBe` RotationState 52 1
    it "should increment" $ do
      countPasses (RotationState 52 1) (Rotation R 48)
        `shouldBe` RotationState 0 2
    it "should not increment" $ do
      countPasses (RotationState 0 2) (Rotation L 5)
        `shouldBe` RotationState 95 2

exampleInput :: Day1Input
exampleInput =
  Day1Input
    50
    ( [ Rotation L 68,
        Rotation L 30,
        Rotation R 48,
        Rotation L 5,
        Rotation R 60,
        Rotation L 55,
        Rotation L 1,
        Rotation L 99,
        Rotation R 14,
        Rotation L 82
      ]
    )
