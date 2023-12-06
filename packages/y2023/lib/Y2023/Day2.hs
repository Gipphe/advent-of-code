module Y2023.Day2
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , input
    , gamesP
    )
where

import Control.Applicative (some)
import Data.Functor (($>))
import Data.Maybe (fromMaybe)
import Data.Void (Void)
import Lib.Util (traceShowLabelId, trim)
import Text.Megaparsec (Parsec, choice, parse, sepBy)
import Text.Megaparsec.Char (char, digitChar, newline, space, string)

import Data.Map.Strict qualified as M
import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> input


task2 :: IO Int
task2 = computeTask2 <$> input


computeTask1 :: String -> Int
computeTask1 = sum . fmap (\(Game i _) -> i) . filter (isPossible limits) . parseInput


computeTask2 :: String -> Int
computeTask2 = sum . traceShowLabelId "powers: " . fmap (power . traceShowLabelId "current game: ") . parseInput


parseInput :: String -> [Game]
parseInput = either (error . show) id . parse gamesP ""


gamesP :: Parser [Game]
gamesP = sepBy gameP newline


gameP :: Parser Game
gameP =
    Game
        <$> (string "Game" *> space *> (read <$> some digitChar))
        <* (char ':' *> space)
        <*> sepBy cubeSetP (char ';' *> space)


cubeSetP :: Parser CubeSet
cubeSetP = CubeSet <$> sepBy cubesP (char ',' *> space)


cubesP :: Parser Cubes
cubesP = Cubes <$> (read <$> some digitChar) <* space <*> colorP


colorP :: Parser Color
colorP =
    choice
        [ string "red" $> Red
        , string "green" $> Green
        , string "blue" $> Blue
        ]


type Parser = Parsec Void String


data Game = Game Int [CubeSet]
    deriving stock (Show)


newtype CubeSet = CubeSet [Cubes]
    deriving stock (Show)


data Cubes = Cubes Int Color
    deriving stock (Show)


data Color
    = Red
    | Green
    | Blue
    deriving stock (Eq, Ord, Show)


limits :: Color -> Int
limits = \case
    Red -> 12
    Green -> 13
    Blue -> 14


isPossible :: (Color -> Int) -> Game -> Bool
isPossible lims (Game _ ss) = all go ss
  where
    go (CubeSet cubes) = all go' cubes
    go' (Cubes n c) = n <= lims c


power :: Game -> Int
power (Game _ sets) = sum $ setPower <$> sets


setPower :: CubeSet -> Int
setPower (CubeSet ss) =
    product . traceShowLabelId "powers in set: " $ fromMaybe 0 . (`M.lookup` ms) <$> [Red, Green, Blue]
  where
    ms = traceShowLabelId "set powers: " $ foldl' go mempty ss
    go m (Cubes n c) =
        M.alter
            ( Just
                . traceShowLabelId ("resulting " <> show c <> ": ")
                . max (traceShowLabelId ("possible " <> show c <> ": ") n)
                . traceShowLabelId ("current " <> show c <> ": ")
                . fromMaybe 0
            )
            c
            m


input :: IO String
input = trim <$> Input.read "day2.example"
