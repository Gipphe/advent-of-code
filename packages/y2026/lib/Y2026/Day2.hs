module Y2026.Day2 (task1, task2) where

import Data.List.Extra (trim)
import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map
import Lib.Input qualified as Input


task1 :: IO Int
task1 = getDistance <$> parsedInput


task2 :: IO Int
task2 = getDistance . rearrange <$> parsedInput


getDistance :: String -> Int
getDistance = snd . foldl' go ('r', 0)
  where
    go (currWaypoint, steps) target =
        let
            currPos = posMap Map.! currWaypoint
            targetPos = clamp $ posMap Map.! target - currPos
        in
            (target, targetPos + steps)


rearrange :: String -> String
rearrange xs = foldMap go (('r' : reverse "oygbv") :: String)
  where
    m = foldl' (\acc c -> Map.insertWith (+) c 1 acc) Map.empty xs
    go :: Char -> String
    go wp =
        replicate
            ( case m Map.!? wp of
                Nothing -> 0
                Just x -> x
            )
            wp


clamp :: Int -> Int
clamp x
    | x < 1 = x + 6
    | otherwise = x


posMap :: Map Char Int
posMap = Map.fromList $ zip waypoints [1 ..]


waypoints :: String
waypoints = "roygbv"


parsedInput :: IO String
parsedInput = trim <$> Input.read "day2"
