module Unit.Y2022.Day4 where

import Test.Tasty.HUnit

import Y2022.Day4


unit_Day4_task1 :: Assertion
unit_Day4_task1 = task1 >>= (@?= 441)


unit_Day4_task2 :: Assertion
unit_Day4_task2 = task2 >>= (@?= 861)
