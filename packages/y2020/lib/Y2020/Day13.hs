module Y2020.Day13
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.List (find, sortOn)
import Data.Maybe (catMaybes, fromJust, mapMaybe)
import Lib.Util (split)

import Data.List.NonEmpty qualified as NonEmpty

import Lib.Input qualified as Input


parseInput :: String -> (Int, [Maybe Int])
parseInput (lines -> [target, times]) =
    (read target, readTime <$> split ',' times)
parseInput _ = error "Not two lines"


parsedInput :: IO (Int, [Maybe Int])
parsedInput = parseInput <$> Input.read "day13"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Integer
task2 = computeTask2 <$> parsedInput


computeTask1 :: (Int, [Maybe Int]) -> Int
computeTask1 (target, times) =
    uncurry (*)
        . fmap (subtract target)
        . maybe (-1, -1) NonEmpty.head
        . NonEmpty.nonEmpty
        . sortOn snd
        $ fmap (maybe (-1) NonEmpty.head . NonEmpty.nonEmpty)
            . omitTooEarlyTimes
            . iterateTime
            <$> catMaybes times
  where
    omitTooEarlyTimes :: (Int, [Int]) -> (Int, [Int])
    omitTooEarlyTimes = fmap (filter (>= target))

    iterateTime :: Int -> (Int, [Int])
    iterateTime x = (x, iterate (+ x) x)


computeTask2 :: (a, [Maybe Int]) -> Integer
computeTask2 = part2CRT . fmap (fmap toInteger) . snd


part2CRT :: [Maybe Integer] -> Integer
part2CRT =
    chineseRemSieve
        . fmap (\(a, n) -> (a `mod` n, n))
        . mapMaybe sequenceA
        . zip [0, -1 ..]


-- fst integer = lhs of mod
-- snd integer = rhs of mod
chineseRemSieve :: [(Integer, Integer)] -> Integer
chineseRemSieve = fst . foldl' f k . sortOn snd
  where
    k = (0, [1])
    f :: (Integer, [Integer]) -> (Integer, Integer) -> (Integer, [Integer])
    f (x, ns) (a, n') =
        (\x' -> (x', n' : ns))
            . fromJust
            . find (\x' -> x' `rem` n' == a)
            $ [x, x + product ns ..]


readTime :: String -> Maybe Int
readTime = \case
    "x" -> Nothing
    t -> Just (read t)
