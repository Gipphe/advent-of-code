module Y2022.Day6
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.Containers.ListUtils (nubIntOn)
import Lib.Util (trim)

import Lib.Input qualified as Input


parseInput :: String -> String
parseInput = trim


parsedInput :: IO String
parsedInput = parseInput <$> Input.read "day6"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: String -> Int
computeTask1 = length . findMarker 4 ""


computeTask2 :: String -> Int
computeTask2 = length . findMarker 14 ""


findMarker :: Int -> String -> String -> String
findMarker n coll xs
    | length (nubIntOn fromEnum test) == length test = test <> coll
    | otherwise = findMarker n newColl rest
  where
    test = take n xs
    (h, rest) = splitAt 1 xs
    newColl = h <> coll
