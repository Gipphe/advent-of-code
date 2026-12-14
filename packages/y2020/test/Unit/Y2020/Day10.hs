module Unit.Y2020.Day10 where

import Test.Tasty.HUnit

import Y2020.Day10


unit_Day10_task1 :: Assertion
unit_Day10_task1 = task1 >>= (@?= 2775)


unit_Day10_task2 :: Assertion
unit_Day10_task2 = task2 >>= (@?= 518344341716992)
