module Unit.Y2021.Day6 where

import Test.Tasty.HUnit

import Y2021.Day6


unit_Day6_task1 :: Assertion
unit_Day6_task1 = task1 >>= (@?= 360268)


unit_Day6_task2 :: Assertion
unit_Day6_task2 = task2 >>= (@?= 1632146183902)
