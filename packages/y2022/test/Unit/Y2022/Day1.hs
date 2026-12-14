module Unit.Y2022.Day1 where

import Test.Tasty.HUnit

import Y2022.Day1


unit_Day1_task1 :: Assertion
unit_Day1_task1 = task1 >>= (@?= 67027)


unit_Day1_task2 :: Assertion
unit_Day1_task2 = task2 >>= (@?= 197291)
