module Y2020Spec (spec_Y2020) where

import Data.Foldable (for_)
import Test.Hspec (Expectation, Spec, it, shouldBe)

import Y2020.Day1 qualified as Day1
import Y2020.Day10 qualified as Day10
import Y2020.Day11 qualified as Day11
import Y2020.Day12 qualified as Day12
import Y2020.Day13 qualified as Day13
import Y2020.Day14 qualified as Day14
import Y2020.Day15 qualified as Day15
import Y2020.Day16 qualified as Day16
import Y2020.Day17 qualified as Day17
import Y2020.Day18 qualified as Day18
import Y2020.Day2 qualified as Day2
import Y2020.Day3 qualified as Day3
import Y2020.Day4 qualified as Day4
import Y2020.Day5 qualified as Day5
import Y2020.Day6 qualified as Day6
import Y2020.Day7 qualified as Day7
import Y2020.Day8 qualified as Day8
import Y2020.Day9 qualified as Day9


tasks :: [Expectation]
tasks =
    [ Day1.task1 >>= (`shouldBe` 1013211)
    , Day1.task2 >>= (`shouldBe` 13891280)
    , Day2.task1 >>= (`shouldBe` 600)
    , Day2.task2 >>= (`shouldBe` 245)
    , Day3.task1 >>= (`shouldBe` 292)
    , Day3.task2 >>= (`shouldBe` 9354744432)
    , Day4.task1 >>= (`shouldBe` 196)
    , Day4.task2 >>= (`shouldBe` 114)
    , Day5.task1 >>= (`shouldBe` 904)
    , Day5.task2 >>= (`shouldBe` 669)
    , Day6.task1 >>= (`shouldBe` 6161)
    , Day6.task2 >>= (`shouldBe` 2971)
    , Day7.task1 >>= (`shouldBe` 144)
    , Day7.task2 >>= (`shouldBe` 5956)
    , Day8.task1 >>= (`shouldBe` 2034)
    , Day8.task2 >>= (`shouldBe` 672)
    , Day9.task1 >>= (`shouldBe` 20874512)
    , Day9.task2 >>= (`shouldBe` 3012420)
    , Day10.task1 >>= (`shouldBe` 2775)
    , Day10.task2 >>= (`shouldBe` 518344341716992)
    , Day11.task1 >>= (`shouldBe` 2222)
    , Day11.task2 >>= (`shouldBe` 2032)
    , Day12.task1 >>= (`shouldBe` 998)
    , Day12.task2 >>= (`shouldBe` 71586)
    , Day13.task1 >>= (`shouldBe` 2298)
    , Day13.task2 >>= (`shouldBe` 783685719679632)
    , Day14.task1 >>= (`shouldBe` 10885823581193)
    , Day14.task2 >>= (`shouldBe` 3816594901962)
    , Day15.task1 >>= (`shouldBe` 468)
    , Day15.task2 >>= (`shouldBe` 1801753)
    , Day16.task1 >>= (`shouldBe` 23044)
    , Day16.task2 >>= (`shouldBe` 3765150732757)
    , Day17.task1 >>= (`shouldBe` 424)
    , Day17.task2 >>= (`shouldBe` 2460)
    , Day18.task1 >>= (`shouldBe` 800602729153)
    , Day18.task2 >>= (`shouldBe` 92173009047076)
    ]


spec_Y2020 :: Spec
spec_Y2020 = do
    for_ (zip [(1 :: Int) ..] tasks) \(idx, expectation) ->
        let
            day = (idx `div` 2) + 1
            taskNum = (idx `mod` 2) + 1
        in
            it ("Day " <> show day <> " task " <> show taskNum) do
                expectation
