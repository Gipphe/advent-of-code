module Y2021.Day4
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.Bifunctor (Bifunctor (second), bimap)
import Data.List (transpose)
import Data.Void (Void)
import Lib.Util (splitOnDoubleNewline, trim)
import Text.Megaparsec
    ( Parsec
    , errorBundlePretty
    , many
    , parse
    , sepBy1
    , some
    , try
    )
import Text.Megaparsec.Char (char, digitChar)

import Data.List.NonEmpty qualified as NonEmpty

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: ([Int], [Board]) -> Int
computeTask1 =
    uncurry (*)
        . second getUnMarkedSum
        . maybe (error "missing board") NonEmpty.head
        . NonEmpty.nonEmpty
        . uncurry iterateBoards


computeTask2 :: ([Int], [Board]) -> Int
computeTask2 =
    uncurry (*) . second getUnMarkedSum . last . uncurry iterateBoards


iterateBoards :: [Int] -> [Board] -> [(Int, Board)]
iterateBoards _ [] = []
iterateBoards [] _ = []
iterateBoards (x : xs) boards = fmap (x,) winners <> iterateBoards xs losers
  where
    boards' = markBoards x boards
    (losers, winners) =
        foldr
            (\b (l, w) -> if hasWon b then (l, b : w) else (b : l, w))
            ([], [])
            boards'


parsedInput :: IO ([Int], [Board])
parsedInput = parseInput <$> Input.read "day4"


newtype Board = Board {unBoard :: [[(Int, Bool)]]}


instance Show Board where
    show (Board rows) = unlines $ fmap (unwords . fmap showCell) rows


showCell :: (Int, Bool) -> String
showCell (x, marked)
    | marked && x < 10 = "> " <> show x <> "<"
    | not marked && x < 10 = "  " <> show x <> " "
    | marked = ">" <> show x <> "<"
    | otherwise = " " <> show x <> " "


markBoards :: Int -> [Board] -> [Board]
markBoards n = fmap (markBoard n)


getUnMarkedSum :: Board -> Int
getUnMarkedSum = sum . mconcat . fmap (fmap fst . filter (not . snd)) . unBoard


markBoard :: Int -> Board -> Board
markBoard x =
    Board
        . fmap (fmap (\(n, m) -> if x == n then (n, True) else (n, m)))
        . unBoard


hasWon :: Board -> Bool
hasWon (Board board) = any (all snd) board || any (all snd) (transpose board)


parseInput :: String -> ([Int], [Board])
parseInput = bimap parseNumberLine parseBoards . separate . lines
  where
    separate (x : "" : xs) = (x, unlines xs)
    separate _ = error "parseInput: empty list"


parseNumberLine :: String -> [Int]
parseNumberLine =
    either (error . errorBundlePretty) id
        . parse parser "numbers"
  where
    parser = sepBy1 numberP (char ',')


parseBoards :: String -> [Board]
parseBoards =
    fmap ((either (error . errorBundlePretty) id . parse boardP "board") . trim)
        . splitOnDoubleNewline
  where
    boardP = Board <$> sepBy1 rowP (char '\n')
    rowP =
        many (char ' ')
            *> (fmap (,False) <$> sepBy1 numberP (try (some (char ' '))))


numberP :: Parser Int
numberP = read <$> some digitChar


type Parser = Parsec Void String
