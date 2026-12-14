module Unit.Y2020.Day3 where

import Test.Tasty.HUnit

import Y2020.Day3


unit_Day3_task1 :: Assertion
unit_Day3_task1 = task1 >>= (@?= 292)


unit_Day3_task2 :: Assertion
unit_Day3_task2 = task2 >>= (@?= 9354744432)
