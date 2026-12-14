module Unit.Y2021.Day9 where

import Test.Tasty.HUnit

import Y2021.Day9


unit_Day9_task1 :: Assertion
unit_Day9_task1 = task1 >>= (@?= 504)


unit_Day9_task2 :: Assertion
unit_Day9_task2 = task2 >>= (@?= 1558722)
