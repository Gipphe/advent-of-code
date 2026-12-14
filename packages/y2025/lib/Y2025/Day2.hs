module Y2025.Day2
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.List.Extra (chunksOf, split)

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [(Int, Int)] -> Int
computeTask1 = sum . filter (not . isIdValid) . (>>= explodeRanges)


computeTask2 :: [(Int, Int)] -> Int
computeTask2 = sum . filter insaneCursedInvalidIdChecker . (>>= explodeRanges)


isIdValid :: Int -> Bool
isIdValid x
    | (length s `mod` 2) /= 0 = True
    | left == right = False
    | otherwise = True
  where
    s = show x
    (left, right) = splitAt (length s `div` 2) s


insaneCursedInvalidIdChecker :: Int -> Bool
insaneCursedInvalidIdChecker n
    | n < 10 = False
    | otherwise = go 1
  where
    digits = (+ 1) . floor @Double . logBase 10 $ fromIntegral n
    s = show n
    go d
        | d > digits `div` 2 = False
        | digits `mod` d == 0 && allIdentical (chunksOf d s) = True
        | otherwise = go (d + 1)


allIdentical :: (Eq a) => [a] -> Bool
allIdentical [] = True
allIdentical (x : xs) = all (== x) xs


explodeRanges :: (Int, Int) -> [Int]
explodeRanges (l, r) = [l .. r]


parseInput :: String -> [(Int, Int)]
parseInput = fmap parseRange . split (== ',')
  where
    parseRange =
        ( \case
            [l, r] -> (read l, read r)
            _ -> error "Invalid range"
        )
            . split (== '-')


parsedInput :: IO [(Int, Int)]
parsedInput = parseInput <$> Input.read "day2"
