module Unit.Y2020.Day6 where

import Test.Tasty.HUnit

import Y2020.Day6


unit_Day6_task1 :: Assertion
unit_Day6_task1 = task1 >>= (@?= 6161)


unit_Day6_task2 :: Assertion
unit_Day6_task2 = task2 >>= (@?= 2971)
