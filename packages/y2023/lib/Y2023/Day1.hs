module Y2023.Day1
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Control.Applicative (asum)
import Data.Bifunctor (Bifunctor (bimap))
import Data.Char (isDigit)
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Maybe (maybeToList)
import Lib.Util (trim)

import Data.List.NonEmpty qualified as NonEmpty
import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: [String] -> Int
computeTask1 = foldl' (+) 0 . fmap computeLine


computeLine :: String -> Int
computeLine [] = 0
computeLine xs =
    read . (\s -> if null s then "0" else s) . (\(f, l) -> maybeToList f <> maybeToList l)
        $ foldl' go (Nothing, Nothing) xs
  where
    go :: (Maybe Char, Maybe Char) -> Char -> (Maybe Char, Maybe Char)
    go fl c
        | isDigit c = case fl of
            (Nothing, Nothing) -> (Just c, Just c)
            (Nothing, l) -> (Just c, l)
            (f, _) -> (f, Just c)
        | otherwise = fl


computeTask2 :: [String] -> Int
computeTask2 [] = 0
computeTask2 xs = foldl' (+) 0 $ read . uncurry (<>) . bimap maybeToList maybeToList . go (Nothing, Nothing) <$> xs
  where
    go :: (Maybe Char, Maybe Char) -> String -> (Maybe Char, Maybe Char)
    go fl "" = fl
    go fl s = case nonEmpty s of
        Nothing -> fl
        Just (x :| rest) ->
            if
                | isDigit x -> go (firstLast fl x) rest
                | couldBeAWord s -> case parseDigit s of
                    Just (i, rest') -> go (firstLast fl i) rest'
                    Nothing -> go fl rest
                | otherwise -> go fl rest

    firstLast :: (Maybe Char, Maybe Char) -> Char -> (Maybe Char, Maybe Char)
    firstLast (Nothing, Nothing) c = (Just c, Just c)
    firstLast (Nothing, l) c = (Just c, l)
    firstLast (f, _) c = (f, Just c)


couldBeAWord :: String -> Bool
couldBeAWord [] = False
couldBeAWord (x : _) = x == 'o' || x == 't' || x == 'f' || x == 's' || x == 'e' || x == 'n'


parseDigit :: String -> Maybe (Char, String)
parseDigit s = asum $ go <$> digits
  where
    go (digit, i) =
        if digit `isPrefixOf` s -- Instead of returning `drop (length digit) s`, we return `tail s` to catch edge cases like `eightwo`.
            then
                Just (i, maybe [] NonEmpty.tail $ nonEmpty s)
            else
                Nothing


digits :: [(String, Char)]
digits =
    [ ("one", '1')
    , ("two", '2')
    , ("three", '3')
    , ("four", '4')
    , ("five", '5')
    , ("six", '6')
    , ("seven", '7')
    , ("eight", '8')
    , ("nine", '9')
    ]


parseInput :: String -> [String]
parseInput = lines . trim


parsedInput :: IO [String]
parsedInput = parseInput <$> Input.read "day1"
