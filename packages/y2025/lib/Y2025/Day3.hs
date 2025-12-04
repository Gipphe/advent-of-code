module Y2025.Day3 (task1, task2, listOfDigitsToInt) where

import Data.Char (digitToInt)
import Data.Foldable (toList)
import Data.Monoid (Sum (..))
import Data.Sequence (Seq (..))
import Lib.Util (seqSubsequences, traceShowLabelId)

import Data.Sequence qualified as Seq
import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> input


computeTask1 :: [Seq Int] -> Int
computeTask1 = sum . fmap (findHighestJoltageBetter 2)


task2 :: IO Int
task2 = computeTask2 <$> input


computeTask2 :: [Seq Int] -> Int
computeTask2 = sum . fmap (findHighestJoltageBetter 12)


findHighestJoltageBetter :: Int -> Seq Int -> Int
findHighestJoltageBetter d xs = listOfDigitsToInt $ traceShowLabelId "digits: " $ findHighestJoltageDigitsBetter d xs


findHighestJoltageDigitsBetter :: Int -> Seq Int -> Seq Int
findHighestJoltageDigitsBetter 0 _ = Empty
findHighestJoltageDigitsBetter _ Empty = Empty
findHighestJoltageDigitsBetter d xs =
    if Seq.length xs <= d
        then
            xs
        else case findHighestFromRemaining $ Seq.take (maximum [d, Seq.length xs - d + 1]) xs of
            (x, i) -> x :<| findHighestJoltageDigitsBetter (d - 1) (Seq.drop (i + 1) xs)


findHighestJoltage :: Int -> Seq Int -> [Int]
findHighestJoltage 0 _ = []
findHighestJoltage _ Empty = []
findHighestJoltage 1 xs = [fst $ findHighestFromRemaining xs]
findHighestJoltage n (rest :|> last') = leftDigit : findHighestJoltage (n - 1) remainingDigits
  where
    (leftDigit, leftDigitIndex) = findHighestFromRemaining rest
    remainingDigits = Seq.drop (leftDigitIndex + 1) (rest :|> last')


findHighestJoltageNaive :: Int -> Seq Int -> Int
findHighestJoltageNaive digits = maximum . fmap listOfDigitsToInt . Seq.filter ((== digits) . Seq.length) . seqSubsequences


listOfDigitsToInt :: Seq Int -> Int
listOfDigitsToInt = foldl' (\acc d -> acc * 10 + d) 0


findHighestFromRemaining :: Seq Int -> (Int, Int)
findHighestFromRemaining =
    Seq.foldlWithIndex
        ( \(old@(highest, _)) newIndex newDigit ->
            if newDigit > highest
                then
                    (newDigit, newIndex)
                else
                    old
        )
        (0, 0)


input :: IO [Seq Int]
input = fmap (Seq.fromList . fmap digitToInt) . lines <$> Input.read "day3"
