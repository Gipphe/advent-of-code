module Unit.Y2021.Day8 where

import Test.Tasty.HUnit

import Y2021.Day8


unit_Day8_task1 :: Assertion
unit_Day8_task1 = task1 >>= (@?= 278)


unit_Day8_task2 :: Assertion
unit_Day8_task2 = task2 >>= (@?= 986179)
