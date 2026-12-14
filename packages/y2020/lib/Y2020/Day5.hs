module Y2020.Day5
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.List (find, sort)
import Data.Maybe (fromMaybe)
import Data.Void (Void)
import Lib.Util (trim)
import Text.Megaparsec (Parsec, count, parse, sepBy)
import Text.Megaparsec.Char (char, eol)

import Lib.Input qualified as Input


parseInput :: String -> [Seat]
parseInput = either error id . parseSeats . trim


parsedInput :: IO [Seat]
parsedInput = parseInput <$> Input.read "day5"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: [Seat] -> Int
computeTask1 = maximum . fmap getSeatID


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask2 :: [Seat] -> Int
computeTask2 input =
    fromMaybe (error "Could not find seat")
        $ find (`notElem` seatIDs) [minimum seatIDs .. maximum seatIDs]
  where
    seatIDs = sort $ getSeatID <$> input


findAxis :: String -> Int
findAxis = \case
    x : xs | x == 'B' || x == 'R' -> (2 ^ length xs) + findAxis xs
    x : xs | x == 'F' || x == 'L' -> findAxis xs
    [] -> 0
    x -> error $ "Unrecognized designator: " <> x


parseSeats :: String -> Either String [Seat]
parseSeats = first show . parse seatsP ""


seatsP :: Parser [Seat]
seatsP = sepBy seatP eol


seatP :: Parser Seat
seatP = do
    designation <- count 10 (char 'F' <|> char 'B' <|> char 'L' <|> char 'R')
    let row = Row $ findAxis (take 7 designation)
        column = Column $ findAxis (drop 7 designation)
    pure $ Seat designation row column


getSeatID :: Seat -> Int
getSeatID (Seat _ (Row row) (Column column)) = row * 8 + column


data Seat = Seat String Row Column


newtype Row = Row Int


newtype Column = Column Int


type Parser = Parsec Void String

-- BFFFBBF
