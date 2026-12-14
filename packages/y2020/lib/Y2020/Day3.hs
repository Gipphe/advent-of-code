module Y2020.Day3
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.List.NonEmpty qualified as NonEmpty
import Lib.Input qualified as Input


parseInput :: String -> [String]
parseInput = lines


parsedInput :: IO [String]
parsedInput = parseInput <$> Input.read "day3"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: [String] -> Int
computeTask1 = countTrees task1Step


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask2 :: [String] -> Int
computeTask2 input = product $ (`countTrees` input) <$> steps
  where
    steps :: [Step]
    steps = [(1, 1), (3, 1), (5, 1), (7, 1), (1, 2)]


type Step = (Int, Int)


task1Step :: Step
task1Step = (3, 1)


slope :: Step -> [String] -> String
slope (stepX, stepY) forest = uncurry findTree <$> take rows slopePlan
  where
    slopePlan = iterate (\(y, x) -> (y + stepX, x + stepY)) (0, 0)
    rows = length forest `div` stepY
    width = length $ maybe [] NonEmpty.head $ NonEmpty.nonEmpty forest
    findTree y x = (forest !! x) !! (y `mod` width)


countTrees :: Step -> [String] -> Int
countTrees step forest = length $ filter ('#' ==) $ slope step forest
