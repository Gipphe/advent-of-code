module Y2025Spec (spec_Y2025) where

import Data.Foldable (for_)
import Test.Hspec (Expectation, Spec, it, shouldBe)

import Y2025.Day1 qualified as Day1
import Y2025.Day2 qualified as Day2


tasks :: [Expectation]
tasks =
    [ check Day1.task1 1129
    , check Day1.task2 6638
    , check Day2.task1 56660955519
    , check Day2.task2 79183223243
    ]


spec_Y2025 :: Spec
spec_Y2025 = do
    for_ (zip [(1 :: Int) ..] tasks) \(idx, expectation) ->
        let
            day = (idx `div` 2) + 1
            taskNum = (idx `mod` 2) + 1
        in
            it ("Day " <> show day <> " task " <> show taskNum) expectation


check :: (Eq a, Show a) => IO a -> a -> Expectation
check actual expected = actual >>= (`shouldBe` expected)
