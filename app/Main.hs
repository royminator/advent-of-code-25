module Main (main) where

import Day1

main :: IO ()
main = readFile "res/day1.txt" >>= print . day1 . stringToInput
