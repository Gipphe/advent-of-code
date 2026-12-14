module Y2020.Day10
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.Sequence (Seq (..), (<|))

import Data.Sequence qualified as Seq

import Lib.Input qualified as Input


parseInput :: String -> Jolts
parseInput = Seq.sort . Seq.fromList . fmap read . lines


parsedInput :: IO Jolts
parsedInput = parseInput <$> Input.read "day10"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: Jolts -> Int
computeTask1 = multiplyJolts . addDeviceJolt . findDiffs 0
  where
    addDeviceJolt = (3 <|)
    multiplyJolts jolts =
        length (Seq.filter (== 1) jolts) * length (Seq.filter (== 3) jolts)


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask2 :: Jolts -> Int
computeTask2 = go 0 $ Seq.singleton 1
  where
    go _ Empty Empty = 0
    go _ (a :<| _) Empty = a
    go i as (l :<| ls) = go l as' ls
      where
        diff = l - i - 1
        s = sum $ Seq.take (3 - diff) as
        as' = foldr (<|) as $ s <| Seq.replicate diff 0


findDiffs :: Jolt -> Jolts -> Seq Int
findDiffs currentJolt = \case
    j :<| js ->
        if j - currentJolt == 1
            then
                1 <| findDiffs j js
            else
                3 <| findDiffs j js
    Empty -> mempty


type Jolts = Seq Jolt


type Jolt = Int
