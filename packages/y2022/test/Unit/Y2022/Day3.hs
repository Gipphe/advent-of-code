module Unit.Y2022.Day3 where

import Test.Tasty.HUnit

import Y2022.Day3


unit_Day3_task1 :: Assertion
unit_Day3_task1 = task1 >>= (@?= 7766)


unit_Day3_task2 :: Assertion
unit_Day3_task2 = task2 >>= (@?= 2415)
