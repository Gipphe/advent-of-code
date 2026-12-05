module Y2026.Day5
    ( task1
    , task2
    , toOctal
    , Button (..)
    , execButton
    ) where

import Control.Applicative (asum)
import Data.List.Extra (nub, permutations, replace)
import Data.Void (Void)
import Debug.Trace (traceShowId)
import Text.Megaparsec (Parsec, between, errorBundlePretty, parse, sepEndBy, some)
import Text.Megaparsec.Char (char, digitChar, string)

import Lib.Input qualified as Input


task1 :: IO Int
task1 =
    sum
        . nub
        . fmap calc
        . buttonPermutations
        . either (error . errorBundlePretty) id
        . parse buttonsP ""
        <$> Input.read "day5"


task2 :: IO Int
task2 =
    sum
        . nub
        . traceShowId
        . fmap safeCalc
        . permutations
        . either (error . errorBundlePretty) id
        . parse buttonsP ""
        <$> Input.read "day5.example"


buttonPermutations :: [a] -> [[a]]
buttonPermutations xs =
    [ [a, b, c]
    | a <- xs
    , b <- xs
    , c <- xs
    ]


calc :: [Button] -> Int
calc = foldl' (\acc button -> execButton button acc) 0


safeCalc :: [Button] -> Int
safeCalc =
    foldl'
        ( \acc button ->
            let res = execButton button acc
            in  if res >= 10000 then acc else res
        )
        0


execButton :: Button -> Int -> Int
execButton = \case
    Append x -> (+ x) . (* 10)
    Div x -> (`div` x)
    Mult x -> (* x)
    Replace from to -> read . replace (show from) (show to) . show
    Oct -> toOctal
    Backspace -> (`div` 10)


toOctal :: Int -> Int
toOctal = go (0 :: Int) (0 :: Int)
  where
    go n acc x
        | x <= 0 = acc
        | otherwise =
            let
                r = x `mod` 8
                q = x `div` 8
            in
                go (n + 1) (acc + r * (10 ^ n)) q


buttonsP :: Parser [Button]
buttonsP = sepEndBy buttonP (char ' ')


buttonP :: Parser Button
buttonP = between (char '[') (char ']') buttonKindP


buttonKindP :: Parser Button
buttonKindP =
    asum
        [ Div . read <$> (char '/' *> some digitChar)
        , Mult . read <$> (char '*' *> some digitChar)
        , do
            firstDigits <- read <$> some digitChar
            asum
                [ string "->" *> (Replace firstDigits . read <$> some digitChar)
                , pure $ Append firstDigits
                ]
        , Replace <$> (read <$> some digitChar) <* string "->" <*> (read <$> some digitChar)
        , Oct <$ string "oct"
        , Backspace <$ string "bksp"
        ]


data Button
    = Append Int
    | Div Int
    | Mult Int
    | Replace Int Int
    | Oct
    | Backspace
    deriving stock (Eq, Show)


type Parser = Parsec Void String
