module Unit.Y2020.Day9 where

import Test.Tasty.HUnit

import Y2020.Day9


unit_Day9_task1 :: Assertion
unit_Day9_task1 = task1 >>= (@?= 20874512)


unit_Day9_task2 :: Assertion
unit_Day9_task2 = task2 >>= (@?= 3012420)
