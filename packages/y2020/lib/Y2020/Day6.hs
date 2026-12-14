module Y2020.Day6
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.List (group, nub, sort)
import Lib.Util (splitOnDoubleNewline)

import Lib.Input qualified as Input


parseInput :: String -> [String]
parseInput = fmap (unwords . lines) . splitOnDoubleNewline


parsedInput :: IO [String]
parsedInput = parseInput <$> Input.read "day6"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: [String] -> Int
computeTask1 = sum . fmap (length . nub . mconcat . words)


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask2 :: [String] -> Int
computeTask2 = sum . fmap countAnswers
  where
    countAnswers :: String -> Int
    countAnswers answers =
        length
            . filter id
            . fmap ((== personsInGroup) . length)
            . group
            . sort
            . mconcat
            . words
            $ answers
      where
        personsInGroup = length $ words answers
