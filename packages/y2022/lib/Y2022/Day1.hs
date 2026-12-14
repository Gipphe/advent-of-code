module Y2022.Day1
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.List (sort)
import Data.Ord (Down (Down, getDown))
import Lib.Util (splitOnDoubleNewline)

import Lib.Input qualified as Input


parseInput :: String -> [[Int]]
parseInput = fmap (fmap read . lines) . splitOnDoubleNewline


parsedInput :: IO [[Int]]
parsedInput = parseInput <$> Input.read "day1"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [[Int]] -> Int
computeTask1 = maximum . fmap sum


computeTask2 :: [[Int]] -> Int
computeTask2 = getDown . sum . take 3 . sort . fmap (Down . sum)
