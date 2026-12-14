module Y2021.Day7
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.List (sort)
import Lib.Util (split)

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [Int] -> Int
computeTask1 xs = sum $ naiveFuelCost avg <$> xs
  where
    avg = naiveOptimalPosition xs


computeTask2 :: [Int] -> Int
computeTask2 xs = sum $ complexFuelCost avg <$> xs
  where
    avg = optimalPosition xs


optimalPosition :: [Int] -> Int
optimalPosition xs = s `div` l
  where
    (s, l) = foldl' (\(s', l') x -> (s' + x, l' + 1)) (0, 0) xs


naiveOptimalPosition :: [Int] -> Int
naiveOptimalPosition xs = sorted !! middlePoint
  where
    sorted = sort xs
    middlePoint = length xs `div` 2


naiveFuelCost :: Int -> Int -> Int
naiveFuelCost x y = abs (x - y)


complexFuelCost :: Int -> Int -> Int
complexFuelCost x k = ((kx ^ (2 :: Int)) + abs kx) `div` 2 where kx = k - x


parseInput :: String -> [Int]
parseInput = fmap read . split ','


parsedInput :: IO [Int]
parsedInput = parseInput <$> Input.read "day7"
