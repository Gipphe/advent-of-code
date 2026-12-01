module Y2022.Day7Spec where

import Test.Tasty.HUnit

import Y2022.Day7


unit_Day7_task1 :: Assertion
unit_Day7_task1 = task1 >>= (@?= 1644735)


unit_Day7_task2 :: Assertion
unit_Day7_task2 = task2 >>= (@?= 1300850)
