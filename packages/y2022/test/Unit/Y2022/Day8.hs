module Unit.Y2022.Day8 where

import Test.Tasty.HUnit

import Y2022.Day8


unit_Day8_task1 :: Assertion
unit_Day8_task1 = task1 >>= (@?= 1820)


unit_Day8_task2 :: Assertion
unit_Day8_task2 = task2 >>= (@?= 385112)
