module Y2021.Day2
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)

import Lib.Input qualified as Input


data Instr = InstrUp Int | InstrDown Int | InstrForward Int


parseInstruction :: String -> Maybe Instr
parseInstruction x
    | "forward " `isPrefixOf` x = InstrForward <$> readMaybe (drop 8 x)
    | "up " `isPrefixOf` x = InstrUp <$> readMaybe (drop 3 x)
    | "down " `isPrefixOf` x = InstrDown <$> readMaybe (drop 5 x)
    | otherwise = Nothing


parseInput :: String -> [Instr]
parseInput =
    fmap (fromMaybe (error "found nothing") . parseInstruction)
        . lines


parsedInput :: IO [Instr]
parsedInput = parseInput <$> Input.read "day2"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: [Instr] -> Int
computeTask1 = go 0 0
  where
    go d f = \case
        (InstrUp n : xs) -> go (d - n) f xs
        (InstrDown n : xs) -> go (d + n) f xs
        (InstrForward n : xs) -> go d (f + n) xs
        [] -> d * f


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask2 :: [Instr] -> Int
computeTask2 = go 0 0 0
  where
    go a d p = \case
        (InstrUp n : xs) -> go (a - n) d p xs
        (InstrDown n : xs) -> go (a + n) d p xs
        (InstrForward n : xs) -> go a (d + (a * n)) (p + n) xs
        [] -> d * p
