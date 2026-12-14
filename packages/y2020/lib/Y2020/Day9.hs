module Y2020.Day9
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.Maybe (fromMaybe)
import Data.Vector (Vector, (!?))
import Text.Read (readMaybe)

import Data.Set qualified as S
import Data.Vector qualified as Vec

import Lib.Input qualified as Input


parseInput :: String -> Vector Int
parseInput =
    fromMaybe (error "Could not read all numbers")
        . traverse readMaybe
        . Vec.fromList
        . lines


parsedInput :: IO (Vector Int)
parsedInput = parseInput <$> Input.read "day9"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: Vector Int -> Int
computeTask1 = either error id . check lim (lim + 1)
  where
    lim = 25


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask2 :: Vector Int -> Int
computeTask2 input = maximum range + minimum range
  where
    lim = 25
    target = either error id $ check lim (lim + 1) input
    range =
        fromMaybe (error "Found no such contiguous run of numbers")
            $ checkContiguous target input


type Pointer = Int


type PreviousNumbersLength = Int


check :: PreviousNumbersLength -> Pointer -> Vector Int -> Either String Int
check lim pp xs = do
    thisNumber <- maybe (Left "pp out of bounds") pure $ xs !? pp
    if thisNumber `S.member` possibleNextValues
        then
            check lim (pp + 1) xs
        else
            Right thisNumber
  where
    previousValues = Vec.slice (pp - lim) lim xs
    possibleNextValues =
        foldr S.insert S.empty
            . Vec.map (\(x, _, _) -> x)
            . Vec.filter (\(_, x, y) -> x /= y)
            $ (\x y -> (x + y, x, y))
                <$> previousValues
                <*> previousValues


checkContiguous :: Int -> Vector Int -> Maybe (Vector Int)
checkContiguous target = go target 0 1
  where
    go tgt start end xs
        | summed == tgt = Just currentSlice
        | summed > tgt = go tgt (start + 1) end xs
        | summed < tgt = go tgt start (end + 1) xs
        | otherwise = Nothing
      where
        currentSlice = Vec.slice start (end - start) xs
        summed = sum $ Vec.toList currentSlice
