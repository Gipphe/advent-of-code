module Y2026.Day8 (task1, task2) where

import Data.Text (Text)

import Data.Text qualified as T
import Lib.Input qualified as Input


task1 :: IO String
task1 =
    process
        . parseInput
        . lines
        <$> Input.read "day8"


-- | Does not terminate in a reasonable amount of time.
-- Each group goes like this:
-- 0 21 432 6543 ...
task2 :: IO String
task2 =
    process
        . updateSecurityProtocol
        . parseInput
        . lines
        <$> Input.read "day8"


parseInput :: [String] -> (String, Int, Int)
parseInput (seed : start : len : _) =
    ( drop 6 seed
    , read $ drop 16 start
    , read $ drop 17 len
    )
parseInput _ = error "Expected 3 lines"


process :: (String, Int, Int) -> String
process (seed, start, len) =
    T.unpack
        . T.take len
        . T.drop (start - 1)
        $ naivePad 1 (start + len)
        $ T.pack seed


naivePad :: Int -> Int -> Text -> Text
naivePad i targetLen xs
    | T.length xs >= targetLen = xs
    | otherwise =
        naivePad (i + 1) targetLen
            $ xs <> T.reverse (T.take i $ T.drop (i - 1) xs)


updateSecurityProtocol :: (Num b) => (a, b, c) -> (a, b, c)
updateSecurityProtocol (seed, start, len) =
    (seed, start + 100000000000000, len)
