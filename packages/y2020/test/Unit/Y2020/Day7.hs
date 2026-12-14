module Unit.Y2020.Day7 where

import Test.Tasty.HUnit

import Y2020.Day7


unit_Day7_task1 :: Assertion
unit_Day7_task1 = task1 >>= (@?= 144)


unit_Day7_task2 :: Assertion
unit_Day7_task2 = task2 >>= (@?= 5956)
