module Day2
  ( day2,
    Range (..),
    sumInvalid,
    part1,
    Day2Input (..),
    parseInput,
  )
where

import Data.List.Split (splitOn)

newtype Day2Input = Day2Input [Range]

data Range = Range String String

newtype Day2Result = Day2Result Int
  deriving (Show)

day2 :: Day2Input -> Day2Result
day2 input = Day2Result $ part1 input

part1 :: Day2Input -> Int
part1 (Day2Input ranges) = sum $ map sumInvalid ranges

sumInvalid :: Range -> Int
sumInvalid (Range x y) =
  let xs = [read x .. read y] :: [Int]
   in sum $ filter isInvalid xs
  where
    isInvalid x' =
      let s = show x'
          (a, b) = splitAt (length s `div` 2) s
       in a == b

parseInput :: String -> Day2Input
parseInput s = Day2Input $ map toRange $ splitOn "," s
  where
    toRange s' =
      let range = splitOn "-" s'
       in Range (head range) (head (tail range))
