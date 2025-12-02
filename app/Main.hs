module Main (main) where

import Day2

main :: IO ()
main = readFile "res/day2.txt" >>= print . day2 . parseInput
