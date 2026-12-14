module Y2025.Day1
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    , Dial (..)
    , addDial
    )
where

import Data.List.Extra (trim)

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [String] -> Int
computeTask1 = length . filter (== Dial 0) . scanl addDial (Dial 50) . fmap parseOp


computeTask2 :: [String] -> Int
computeTask2 = length . filter (== Dial 0) . scanl addDial (Dial 50) . (>>= explode) . fmap parseOp


explode :: Int -> [Int]
explode x = replicate (abs x) (1 * (x `div` abs x))


parseOp :: String -> Int
parseOp = read . signs
  where
    signs = \case
        'R' : rest -> rest
        'L' : rest -> '-' : rest
        x -> x


parseInput :: String -> [String]
parseInput = lines . trim


parsedInput :: IO [String]
parsedInput = parseInput <$> Input.read "day1"


data Dial = Dial Int
    deriving stock (Eq, Show)


addDial :: Dial -> Int -> Dial
addDial (Dial dial) diff = Dial $ x `mod` 100
  where
    x = dial + diff
