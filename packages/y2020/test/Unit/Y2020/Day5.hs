module Unit.Y2020.Day5 where

import Test.Tasty.HUnit

import Y2020.Day5


unit_Day5_task1 :: Assertion
unit_Day5_task1 = task1 >>= (@?= 904)


unit_Day5_task2 :: Assertion
unit_Day5_task2 = task2 >>= (@?= 669)
