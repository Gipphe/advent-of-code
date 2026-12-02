module Y2022Spec (spec_Y2022) where

import Data.Foldable (for_)
import Test.Hspec (Expectation, Spec, it, shouldBe)

import Y2022.Day1 qualified as Day1
import Y2022.Day2 qualified as Day2
import Y2022.Day3 qualified as Day3
import Y2022.Day4 qualified as Day4
import Y2022.Day5 qualified as Day5
import Y2022.Day6 qualified as Day6
import Y2022.Day7 qualified as Day7
import Y2022.Day8 qualified as Day8


tasks :: [Expectation]
tasks =
    [ check Day1.task1 67027
    , check Day1.task2 197291
    , check Day2.task1 12772
    , check Day2.task2 11618
    , check Day3.task1 7766
    , check Day3.task2 2415
    , check Day4.task1 441
    , check Day4.task2 861
    , check Day5.task1 "GRTSWNJHH"
    , check Day5.task2 "QLFQDBBHM"
    , check Day6.task1 1848
    , check Day6.task2 2308
    , check Day7.task1 1644735
    , check Day7.task2 1300850
    , check Day8.task1 1820
    , check Day8.task2 385112
    ]


spec_Y2022 :: Spec
spec_Y2022 = do
    for_ (zip [(1 :: Int) ..] tasks) \(idx, expectation) ->
        let
            day = (idx `div` 2) + 1
            taskNum = (idx `mod` 2) + 1
        in
            it ("Day " <> show day <> " task " <> show taskNum) expectation


check :: (Eq a, Show a) => IO a -> a -> Expectation
check actual expected = actual >>= (`shouldBe` expected)
