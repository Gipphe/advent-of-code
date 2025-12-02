module Y2025.Day2 (someDay2) where

import Data.List.Extra (chunksOf, split)

import Day (SomeDay (..), runTask)

import Y2025.Input qualified as Input


someDay2 :: SomeDay
someDay2 = SomeDay @2 do
    runTask @1 $ pure $ computeTask1 input
    runTask @2 $ pure $ computeTask2 input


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


input :: [(Int, Int)]
input = fmap parseRange . split (== ',') $ Input.day2
  where
    parseRange =
        ( \case
            [l, r] -> (read l, read r)
            _ -> error "Invalid range"
        )
            . split (== '-')
