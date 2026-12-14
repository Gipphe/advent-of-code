module Unit.Y2021.Day3 where

import Test.Tasty.HUnit

import Y2021.Day3


unit_Day3_task1 :: Assertion
unit_Day3_task1 = task1 >>= (@?= 741950)


unit_Day3_task2 :: Assertion
unit_Day3_task2 = task2 >>= (@?= 903810)
