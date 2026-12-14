module Y2026.Day1 (task1, task2) where

import Data.List (sortOn)
import Data.List.Extra (trim)
import Data.Map (Map)
import Data.Ord (Down (..))

import Data.Map.Strict qualified as Map

import Lib.Input qualified as Input


task1 :: IO Int
task1 = calc Down


task2 :: IO Int
task2 = calc id


calc :: (Ord b) => (Int -> b) -> IO Int
calc mkOrd =
    foldl' (*) 1
        . fmap fst
        . take 3
        . sortOn (mkOrd . snd)
        . Map.toList
        . foldr
            (\x m -> Map.insertWith (+) x 1 m)
            (Map.empty :: Map Int Int)
        . fmap read
        . lines
        . trim
        <$> Input.read "day1"
