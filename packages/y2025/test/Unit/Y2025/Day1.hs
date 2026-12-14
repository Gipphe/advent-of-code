module Unit.Y2025.Day1 (spec_Day1, unit_task1, unit_task2) where

import Test.Hspec
import Test.Tasty.HUnit (Assertion, (@?=))

import Y2025.Day1


spec_Day1 :: Spec
spec_Day1 = do
    describe "Dial" do
        describe "addDial" do
            it "adds without wrapping" do
                addDial (Dial 0) 1 `shouldBe` Dial 1
            it "subtracts without wrapping" do
                addDial (Dial 10) (-2) `shouldBe` Dial 8
            it "adds with wrapping" do
                addDial (Dial 99) 1 `shouldBe` Dial 0
            it "subtracts with wrapping" do
                addDial (Dial 0) (-1) `shouldBe` Dial 99
            it "subtracts more" do
                addDial (Dial 10) (-30) `shouldBe` Dial 80
            it "adds with multi wrapping" do
                addDial (Dial 50) 230 `shouldBe` Dial 80
            it "subtracts with multi wrapping" do
                addDial (Dial 50) (-230) `shouldBe` Dial 20


unit_task1 :: Assertion
unit_task1 = task1 >>= (@?= 1129)


unit_task2 :: Assertion
unit_task2 = task2 >>= (@?= 6638)
