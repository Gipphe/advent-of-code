module Unit.Y2020.Day17 where

import Test.Tasty.HUnit

import Y2020.Day17


unit_Day17_task1 :: Assertion
unit_Day17_task1 = task1 >>= (@?= 424)


unit_Day17_task2 :: Assertion
unit_Day17_task2 = task2 >>= (@?= 2460)
