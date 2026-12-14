module Unit.Y2020.Day11 where

import Test.Tasty.HUnit

import Y2020.Day11


unit_Day11_task1 :: Assertion
unit_Day11_task1 = task1 >>= (@?= 2222)


unit_Day11_task2 :: Assertion
unit_Day11_task2 = task2 >>= (@?= 2032)
