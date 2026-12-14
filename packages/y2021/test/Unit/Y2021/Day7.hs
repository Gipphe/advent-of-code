module Unit.Y2021.Day7 where

import Test.Tasty.HUnit

import Y2021.Day7


unit_Day7_task1 :: Assertion
unit_Day7_task1 = task1 >>= (@?= 331067)


unit_Day7_task2 :: Assertion
unit_Day7_task2 = task2 >>= (@?= 92881128)
