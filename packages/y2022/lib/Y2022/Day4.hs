module Y2022.Day4
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Lib.Util (split)

import Lib.Input qualified as Input


parseInput :: String -> [Pair]
parseInput = fmap parsePair . lines


parsedInput :: IO [Pair]
parsedInput = parseInput <$> Input.read "day4"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [Pair] -> Int
computeTask1 = length . filter (== True) . fmap oneFullyContainsTheOther


computeTask2 :: [Pair] -> Int
computeTask2 = length . filter (== True) . fmap hasOverlap


data Range = Range Int Int


parseRange :: String -> Range
parseRange s = case split '-' s of
    (start : end : _) -> Range (read start) (read end)
    unknown -> error $ "invalid range: " <> show unknown


data Pair = Pair Range Range


parsePair :: String -> Pair
parsePair xs = case split ',' xs of
    (left : right : _) -> Pair (parseRange left) (parseRange right)
    unknown -> error $ "invalid pair: " <> show unknown


oneFullyContainsTheOther :: Pair -> Bool
oneFullyContainsTheOther (Pair (Range l1 r1) (Range l2 r2)) =
    (l1 <= l2 && r2 <= r1) || (l2 <= l1 && r1 <= r2)


hasOverlap :: Pair -> Bool
hasOverlap (Pair (Range l1 r1) (Range l2 r2))
    | r1 < l2 = False
    | r2 < l1 = False
    | otherwise = True
