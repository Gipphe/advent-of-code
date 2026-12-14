module Unit.Y2021.Day5 where

import Test.Tasty.HUnit

import Y2021.Day5


unit_Day5_task1 :: Assertion
unit_Day5_task1 = task1 >>= (@?= 5585)


unit_Day5_task2 :: Assertion
unit_Day5_task2 = task2 >>= (@?= 17193)
