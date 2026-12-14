module Unit.Y2022.Day6 where

import Test.Tasty.HUnit

import Y2022.Day6


unit_Day6_task1 :: Assertion
unit_Day6_task1 = task1 >>= (@?= 1848)


unit_Day6_task2 :: Assertion
unit_Day6_task2 = task2 >>= (@?= 2308)
