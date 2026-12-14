module Unit.Y2020.Day12 where

import Test.Tasty.HUnit

import Y2020.Day12


unit_Day12_task1 :: Assertion
unit_Day12_task1 = task1 >>= (@?= 998)


unit_Day12_task2 :: Assertion
unit_Day12_task2 = task2 >>= (@?= 71586)
