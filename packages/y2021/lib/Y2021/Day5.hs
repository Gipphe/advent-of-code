module Y2021.Day5
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.Void (Void)
import Text.Megaparsec (errorBundlePretty, parse, sepEndBy1, some)
import Text.Megaparsec.Char (char, digitChar, string)

import Data.Map.Strict qualified as M

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: Field -> Int
computeTask1 = doWerk enumerateLine


computeTask2 :: Field -> Int
computeTask2 = doWerk enumerateLineAndDiags


doWerk :: (Line -> [Point]) -> Field -> Int
doWerk f =
    M.size
        . M.filter (>= 2)
        . M.fromListWith (+)
        . mconcat
        . fmap (fmap (,1 :: Int) . f)
        . unField


parsedInput :: IO Field
parsedInput = parseInput <$> Input.read "day5"


data Point = Point {-# UNPACK #-} !Int {-# UNPACK #-} !Int
    deriving stock (Eq, Ord)


instance Show Point where
    show (Point x y) = show x <> "," <> show y


data Line = Line {-# UNPACK #-} !Point {-# UNPACK #-} !Point
    deriving stock (Eq, Ord)


instance Show Line where
    show (Line start end) = show start <> " -> " <> show end


enumerateLine :: Line -> [Point]
enumerateLine (Line (Point x1 y1) (Point x2 y2))
    | x1 == x2 = Point x1 <$> [min y1 y2 .. max y1 y2]
    | y1 == y2 = flip Point y1 <$> [min x1 x2 .. max x1 x2]
    | otherwise = []


enumerateLineAndDiags :: Line -> [Point]
enumerateLineAndDiags (Line (Point x1 y1) (Point x2 y2))
    | x1 == x2 = Point x1 <$> [min y1 y2 .. max y1 y2]
    | y1 == y2 = flip Point y1 <$> [min x1 x2 .. max x1 x2]
    | otherwise = uncurry Point <$> zip xr yr
  where
    xr = (if x1 > x2 then reverse else id) [min x1 x2 .. max x1 x2]
    yr = (if y1 > y2 then reverse else id) [min y1 y2 .. max y1 y2]


newtype Field = Field {unField :: [Line]}
    deriving stock (Eq, Ord)


parseInput :: String -> Field
parseInput =
    either (error . errorBundlePretty @_ @Void) id
        . parse fieldP "field"
  where
    fieldP = Field <$> sepEndBy1 lineP (char '\n')
    lineP = Line <$> coordP <* string " -> " <*> coordP
    coordP = Point <$> numberP <* char ',' <*> numberP
    numberP = read <$> some digitChar
