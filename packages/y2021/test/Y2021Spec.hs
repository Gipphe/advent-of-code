module Y2021Spec (spec_Y2021) where

import Data.Foldable (for_)
import Test.Hspec (Expectation, Spec, it, shouldBe)

import Y2021.Day1 qualified as Day1
import Y2021.Day10 qualified as Day10
import Y2021.Day11 qualified as Day11
import Y2021.Day12 qualified as Day12
import Y2021.Day2 qualified as Day2
import Y2021.Day3 qualified as Day3
import Y2021.Day4 qualified as Day4
import Y2021.Day5 qualified as Day5
import Y2021.Day6 qualified as Day6
import Y2021.Day7 qualified as Day7
import Y2021.Day8 qualified as Day8
import Y2021.Day9 qualified as Day9


tasks :: [Expectation]
tasks =
    [ Day1.task1 >>= (`shouldBe` 1532)
    , Day1.task2 >>= (`shouldBe` 1571)
    , Day2.task1 >>= (`shouldBe` 1947824)
    , Day2.task2 >>= (`shouldBe` 1813062561)
    , Day3.task1 >>= (`shouldBe` 741950)
    , Day3.task2 >>= (`shouldBe` 903810)
    , Day4.task1 >>= (`shouldBe` 55770)
    , Day4.task2 >>= (`shouldBe` 2980)
    , Day5.task1 >>= (`shouldBe` 5585)
    , Day5.task2 >>= (`shouldBe` 17193)
    , Day6.task1 >>= (`shouldBe` 360268)
    , Day6.task2 >>= (`shouldBe` 1632146183902)
    , Day7.task1 >>= (`shouldBe` 331067)
    , Day7.task2 >>= (`shouldBe` 92881128)
    , Day8.task1 >>= (`shouldBe` 278)
    , Day8.task2 >>= (`shouldBe` 986179)
    , Day9.task1 >>= (`shouldBe` 504)
    , Day9.task2 >>= (`shouldBe` 1558722)
    , Day10.task1 >>= (`shouldBe` 193275)
    , Day10.task2 >>= (`shouldBe` 2429644557)
    , Day11.task1 >>= (`shouldBe` 1588)
    , Day11.task2 >>= (`shouldBe` 517)
    , Day12.task1 >>= (`shouldBe` 2)
    ]


spec_Y2021 :: Spec
spec_Y2021 = do
    for_ (zip [(1 :: Int) ..] tasks) \(idx, expectation) ->
        let
            day = (idx `div` 2) + 1
            taskNum = (idx `mod` 2) + 1
        in
            it ("Day " <> show day <> " task " <> show taskNum) do
                expectation
