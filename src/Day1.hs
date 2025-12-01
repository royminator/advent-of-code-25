module Day1
  ( day1,
    Day1Input (..),
    Day1Result (..),
    Rotation (..),
    Direction (..),
    stringToInput,
    countZero,
    countPasses,
    part1,
    part2,
    RotationState (..),
  )
where

data Day1Input = Day1Input Int [Rotation]

data Day1Result = Day1Result Int Int
  deriving (Show)

data Rotation = Rotation Direction Int

data Direction = L | R
  deriving (Show)

data RotationState = RotationState Int Int
  deriving (Eq, Show)

day1 :: Day1Input -> Day1Result
day1 input = Day1Result (part1 input) (part2 input)

part ::
  (RotationState -> Rotation -> RotationState) ->
  Day1Input ->
  Int
part counter input =
  let (RotationState _ passes) = rotateDial input counter
   in passes

part1 :: Day1Input -> Int
part1 = part countZero

part2 :: Day1Input -> Int
part2 = part countPasses

rotateDial ::
  Day1Input ->
  (RotationState -> Rotation -> RotationState) ->
  RotationState
rotateDial (Day1Input start rotations) countFn =
  foldl countFn (RotationState start 0) rotations

stringToInput :: String -> Day1Input
stringToInput s = Day1Input 50 $ map lineToRotation (lines s)
  where
    lineToRotation ('R' : xs) = Rotation R (read xs)
    lineToRotation ('L' : xs) = Rotation L (read xs)
    lineToRotation _ = error "invalid"

countZero :: RotationState -> Rotation -> RotationState
countZero (RotationState start passes) (Rotation dir x) =
  updateState (rotate start x dir) passes
  where
    updateState 0 passes' = RotationState 0 (passes' + 1)
    updateState dial' passes' = RotationState dial' passes'

rotate :: Int -> Int -> Direction -> Int
rotate start' x' R = mod (start' + x') 100
rotate start' x' L = mod (start' - x') 100

countPasses :: RotationState -> Rotation -> RotationState
countPasses (RotationState start passes) (Rotation dir x) =
  let nPasses = incrementPasses start x dir
   in RotationState (rotate start x dir) (nPasses + passes)
  where
    incrementPasses 0 x' _ = div x' 100
    incrementPasses start' x' L = div (100 - start' + x') 100
    incrementPasses start' x' R = div (start' + x') 100
