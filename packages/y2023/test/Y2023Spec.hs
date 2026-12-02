module Y2023Spec (spec_Y2023) where

import Data.Foldable (for_)
import Test.Hspec (Expectation, Spec, it, shouldBe)

import Y2023.Day1 qualified as Day1


tasks :: [Expectation]
tasks =
    [ check Day1.task1 54990
    , check Day1.task2 54473
    ]


spec_Y2023 :: Spec
spec_Y2023 = do
    for_ (zip [(1 :: Int) ..] tasks) \(idx, expectation) ->
        let
            day = (idx `div` 2) + 1
            taskNum = (idx `mod` 2) + 1
        in
            it ("Day " <> show day <> " task " <> show taskNum) expectation


check :: (Eq a, Show a) => IO a -> a -> Expectation
check actual expected = actual >>= (`shouldBe` expected)
