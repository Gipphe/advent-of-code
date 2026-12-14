module Y2021.Day1
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Lib.Input qualified as Input


parseInput :: String -> [Int]
parseInput = fmap read . lines


parsedInput :: IO [Int]
parsedInput = parseInput <$> Input.read "day1"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [Int] -> Int
computeTask1 (x : y : rest)
    | y > x = 1 + remaining
    | otherwise = remaining
  where
    remaining = computeTask1 $ y : rest
computeTask1 _ = 0


computeTask2 :: [Int] -> Int
computeTask2 (a : b : c : d : rest)
    | a + b + c < b + c + d = 1 + remaining
    | otherwise = remaining
  where
    remaining = computeTask2 $ b : c : d : rest
computeTask2 _ = 0
