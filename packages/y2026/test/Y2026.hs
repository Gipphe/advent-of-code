module Y2026 (spec_Y2026) where

import Data.Foldable (for_)
import Test.Hspec (Spec, it, shouldBe)

import Y2026.Day1 qualified as Day1
import Y2026.Day2 qualified as Day2


tasks :: [(IO Int, Int)]
tasks =
    [ (Day1.task1, 33712536)
    , (Day1.task2, 39373224)
    , (Day2.task1, 3790)
    , (Day2.task2, 6409)
    ]


spec_Y2026 :: Spec
spec_Y2026 = do
    for_ (zip [(1 :: Int) ..] tasks) \(idx, (getActual, expected)) ->
        let
            day = (idx `div` 2) + 1
            taskNum = (idx `mod` 2) + 1
        in
            it ("Day " <> show day <> " task " <> show taskNum) do
                actual <- getActual
                actual `shouldBe` expected
