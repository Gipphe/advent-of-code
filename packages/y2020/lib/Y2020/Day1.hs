module Y2020.Day1
    ( task1
    , task2
    , parsedInput
    )
where

import Data.List (find)

import Lib.Input qualified as Input


parseInput :: String -> [Int]
parseInput = fmap read . lines


parsedInput :: IO [Int]
parsedInput = parseInput <$> Input.read "day1"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: [Int] -> Int
computeTask1 input = case foldr findMatch Nothing input of
    Nothing -> error "Did not find an answer"
    Just res -> res
  where
    findMatch x = \case
        Nothing -> (* x) <$> find (\y -> x + y == 2020) input
        res -> res


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask2 :: [Int] -> Int
computeTask2 input = case theAnswer of
    Nothing -> error "Did not find an answer"
    Just res -> res
  where
    allInputs = [(x, y, z) | x <- input, y <- input, z <- input]
    theAnswer =
        (\(x, y, z) -> x * y * z)
            <$> find (\(x, y, z) -> x + y + z == 2020) allInputs
