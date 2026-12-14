module Y2021.Day3
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Control.Arrow ((&&&))
import Data.Bifunctor (bimap)
import Data.Char (digitToInt)
import Data.List (transpose)
import GHC.Float (int2Double)

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [[Int]] -> Int
computeTask1 =
    uncurry (*)
        . bimap mergeBinary mergeBinary
        . unzip
        . fmap ((gammaRate &&& epsilonRate) . average)
        . transpose


computeTask2 :: [[Int]] -> Int
computeTask2 xs = oxy * co2
  where
    oxy = mergeBinary $ computeDumb gammaRate xs
    co2 = mergeBinary $ computeDumb epsilonRate xs


computeDumb :: (Double -> Int) -> [[Int]] -> [Int]
computeDumb decide = go 0
  where
    go _ [] = error "computeDumb: empty list"
    go _ [x] = x
    go idx xs = go (idx + 1) $ filter (\x -> x !! idx == ref) xs
      where
        ref = decide . average $ transpose xs !! idx


average :: [Int] -> Double
average xs
    | null xs =
        error "empty list"
    | otherwise =
        uncurry (/)
            $ foldl' (\(!total, !count) x -> (total + x, count + 1)) (0, 0)
            $ fmap int2Double xs


gammaRate :: Double -> Int
gammaRate x
    | x >= 0.5 = 1
    | otherwise = 0


epsilonRate :: Double -> Int
epsilonRate x
    | x >= 0.5 = 0
    | otherwise = 1


mergeBinary :: [Int] -> Int
mergeBinary = go 0 . reverse
  where
    go :: Int -> [Int] -> Int
    go n (x : xs) = x * 2 ^ n + go (n + 1) xs
    go _ [] = 0


parseInput :: String -> [[Int]]
parseInput = fmap (fmap digitToInt) . lines


parsedInput :: IO [[Int]]
parsedInput = parseInput <$> Input.read "day3"
