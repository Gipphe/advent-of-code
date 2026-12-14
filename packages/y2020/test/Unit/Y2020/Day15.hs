module Unit.Y2020.Day15 where

import Test.Tasty.HUnit

import Y2020.Day15


unit_Day15_task1 :: Assertion
unit_Day15_task1 = task1 >>= (@?= 468)


unit_Day15_task2 :: Assertion
unit_Day15_task2 = task2 >>= (@?= 1801753)
