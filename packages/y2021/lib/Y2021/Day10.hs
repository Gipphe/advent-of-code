module Y2021.Day10
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.Maybe (isNothing, mapMaybe)
import Lib.Util (median)

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [String] -> Int
computeTask1 = sum . mapMaybe findLineError


computeTask2 :: [String] -> Int
computeTask2 =
    median
        . fmap (findMissingCloser . fst)
        . filter (\(_, x) -> isNothing x)
        . fmap (\x -> (x, findLineError x))


findLineError :: String -> Maybe Int
findLineError = go []
  where
    go _ [] = Nothing
    go stack (x : xs) = case x of
        '(' -> go (')' : stack) xs
        '[' -> go (']' : stack) xs
        '<' -> go ('>' : stack) xs
        '{' -> go ('}' : stack) xs
        c -> findInStack c
      where
        findInStack c = case stack of
            [] -> Nothing
            (y : stack')
                | y == c -> go stack' xs
                | otherwise -> Just $ corruptScore c


corruptScore :: Char -> Int
corruptScore = \case
    ')' -> 3
    ']' -> 57
    '}' -> 1197
    '>' -> 25137
    _ -> 0


findMissingCloser :: String -> Int
findMissingCloser = go []
  where
    go stack [] = stackScore stack
    go stack (x : xs) = case x of
        '(' -> go (')' : stack) xs
        '[' -> go (']' : stack) xs
        '<' -> go ('>' : stack) xs
        '{' -> go ('}' : stack) xs
        c -> findInStack c
      where
        findInStack c = case stack of
            [] -> stackScore stack
            (y : stack')
                | y == c -> go stack' xs
                | otherwise -> stackScore (y : stack')
    stackScore = foldl' (flip addMissingScore) 0


addMissingScore :: Char -> Int -> Int
addMissingScore c x =
    x * 5 + case c of
        ')' -> 1
        ']' -> 2
        '}' -> 3
        '>' -> 4
        _ -> 0


parseInput :: String -> [String]
parseInput = filter (not . null) . lines


parsedInput :: IO [String]
parsedInput = parseInput <$> Input.read "day10"
