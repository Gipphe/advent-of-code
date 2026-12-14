module Unit.Y2022.Day2 where

import Test.Tasty.HUnit

import Y2022.Day2


unit_Day2_task1 :: Assertion
unit_Day2_task1 = task1 >>= (@?= 12772)


unit_Day2_task2 :: Assertion
unit_Day2_task2 = task2 >>= (@?= 11618)
