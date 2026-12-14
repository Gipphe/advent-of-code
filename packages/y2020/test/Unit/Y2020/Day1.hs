module Unit.Y2020.Day1 where

import Test.Tasty.HUnit

import Y2020.Day1


unit_Day1_task1 :: Assertion
unit_Day1_task1 = task1 >>= (@?= 1013211)


unit_Day1_task2 :: Assertion
unit_Day1_task2 = task2 >>= (@?= 13891280)
