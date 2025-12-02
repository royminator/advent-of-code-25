module Day2
  ( day2,
    Range (..),
    sumInvalid,
    isRepTwice,
    isRepN,
    part1,
    Day2Input (..),
    parseInput,
  )
where

import Data.List.Split (splitOn)

newtype Day2Input = Day2Input [Range]

data Range = Range String String

data Day2Result = Day2Result Int Int
  deriving (Show)

day2 :: Day2Input -> Day2Result
day2 input = Day2Result (part1 input) (part2 input)

part :: (Int -> Bool) -> Day2Input -> Int
part isInvalid (Day2Input ranges) =
  sum $ map (sumInvalid isInvalid) ranges

part1 :: Day2Input -> Int
part1 = part isRepTwice

part2 :: Day2Input -> Int
part2 = part isRepN

sumInvalid :: (Int -> Bool) -> Range -> Int
sumInvalid isInvalid (Range x y) =
  let xs = [read x .. read y]
   in sum $ filter isInvalid xs

isRepTwice :: Int -> Bool
isRepTwice x =
  let s = show x
      (a, b) = splitAt (length s `div` 2) s
   in a == b

isRepN :: Int -> Bool
isRepN x =
  let s = show x
      l = length s
      winSizes = [1 .. l `div` 2]
      repeats w =
        let cs = chunk w s
         in all (== head cs) cs
   in any repeats winSizes

parseInput :: String -> Day2Input
parseInput s = Day2Input $ map toRange $ splitOn "," s
  where
    toRange s' =
      let range = splitOn "-" s'
       in Range (head range) (head (tail range))

chunk :: Int -> [a] -> [[a]]
chunk _ [] = []
chunk n xs = y1 : chunk n y2
  where
    (y1, y2) = splitAt n xs
