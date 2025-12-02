module Y2025.Day1
    ( someDay1
    , computeTask1
    , Dial (..)
    , addDial
    ) where

import Data.List.Extra (trim)

import Day (SomeDay (..), Task, runTask)
import Y2025.Input (day1Input)


someDay1 :: SomeDay
someDay1 = SomeDay @1 do
    runTask day1Task1
    runTask @2 $ pure $ computeTask2 input


day1Task1 :: Task 1 Int
day1Task1 = pure $ computeTask1 input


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


input :: [String]
input = lines $ trim day1Input


data Dial = Dial Int
    deriving stock (Eq, Show)


addDial :: Dial -> Int -> Dial
addDial (Dial dial) diff = Dial $ x `mod` 100
  where
    x = dial + diff
