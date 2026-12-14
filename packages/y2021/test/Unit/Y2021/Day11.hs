module Unit.Y2021.Day11 where

import Test.Tasty.HUnit

import Y2021.Day11


unit_Day11_task1 :: Assertion
unit_Day11_task1 = task1 >>= (@?= 1588)


unit_Day11_task2 :: Assertion
unit_Day11_task2 = task2 >>= (@?= 517)
