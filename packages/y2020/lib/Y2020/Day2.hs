module Y2020.Day2
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.Bifunctor (first)
import Data.Vector (Vector, (!?))
import Data.Void (Void)
import Text.Megaparsec (Parsec, label, many, manyTill, parse, some)
import Text.Megaparsec.Char (char, digitChar, eol, letterChar, space)
import Text.Read (readMaybe)

import Data.Vector qualified as Vec
import Lib.Input qualified as Input


data Pw = Pw
    { pwFrom :: Int
    , pwTo :: Int
    , pwChar :: Char
    , pwPw :: Vector Char
    }


parseInput :: String -> [Pw]
parseInput = either error id . parsePws


parsedInput :: IO [Pw]
parsedInput = parseInput <$> Input.read "day2"


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: [Pw] -> Int
computeTask1 = length . filter id . fmap validatePw


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask2 :: [Pw] -> Int
computeTask2 = length . filter id . fmap validateWithRealPolicy


validatePw :: Pw -> Bool
validatePw Pw {pwFrom, pwTo, pwChar, pwPw} =
    isWithinLimits
        $ foldr countChar 0 pwPw
  where
    countChar c = if c == pwChar then (+ 1) else id
    isWithinLimits x = x >= pwFrom && x <= pwTo


validateWithRealPolicy :: Pw -> Bool
validateWithRealPolicy Pw {pwFrom, pwTo, pwChar, pwPw} =
    (pwPw !? (pwFrom - 1) == Just pwChar) /= (pwPw !? (pwTo - 1) == Just pwChar)


parsePws :: String -> Either String [Pw]
parsePws = first show . parse (many pwP) ""


pwP :: Parser Pw
pwP = do
    pwFrom <- readDigit =<< label "from" (some digitChar)
    (_ :: Char) <- char '-'
    pwTo <- readDigit =<< label "to" (some digitChar)
    space
    pwChar <- label "pwChar" letterChar
    (_ :: Char) <- char ':'
    space
    pwPw <- Vec.fromList <$> manyTill letterChar eol
    pure $ Pw {pwFrom, pwTo, pwChar, pwPw}
  where
    readDigit :: String -> Parser Int
    readDigit = maybe (fail "not a digit") pure . readMaybe


type Parser = Parsec Void String
