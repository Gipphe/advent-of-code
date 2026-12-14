module Y2021.Day6
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Control.Arrow ((&&&))
import Data.List (group, sort)
import Lib.Util (split)

import Data.List.NonEmpty qualified as NonEmpty

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [FishGroup] -> Int
computeTask1 = sum . fmap numFish . iterateFish 80


computeTask2 :: [FishGroup] -> Int
computeTask2 = sum . fmap numFish . iterateFish 256


iterateFish :: Int -> [FishGroup] -> [FishGroup]
iterateFish 0 fs = fs
iterateFish n fs = iterateFish (n - 1) $ genFish fs


genFish :: [FishGroup] -> [FishGroup]
genFish fs =
    if new == 0
        then
            rest
        else
            FishGroup 6 new : FishGroup 8 new : rest
  where
    (z, nz) = span ((<= 0) . lifetime) $ sort fs
    rest = (\(FishGroup l n) -> FishGroup (l - 1) n) <$> nz
    new = sum $ numFish <$> z


parseInput :: String -> [FishGroup]
parseInput =
    fmap (uncurry FishGroup . ((maybe undefined NonEmpty.head . NonEmpty.nonEmpty) &&& length))
        . group
        . sort
        . fmap read
        . split ','


parsedInput :: IO [FishGroup]
parsedInput = parseInput <$> Input.read "day6"


data FishGroup = FishGroup
    { lifetime :: {-# UNPACK #-} !Int
    , numFish :: {-# UNPACK #-} !Int
    }
    deriving stock (Eq, Ord)
