module Unit.Y2021.Day10 where

import Test.Tasty.HUnit

import Y2021.Day10


unit_Day10_task1 :: Assertion
unit_Day10_task1 = task1 >>= (@?= 193275)


unit_Day10_task2 :: Assertion
unit_Day10_task2 = task2 >>= (@?= 2429644557)
