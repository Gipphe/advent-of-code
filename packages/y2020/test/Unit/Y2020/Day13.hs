module Unit.Y2020.Day13 where

import Test.Tasty.HUnit

import Y2020.Day13


unit_Day13_task1 :: Assertion
unit_Day13_task1 = task1 >>= (@?= 2298)


unit_Day13_task2 :: Assertion
unit_Day13_task2 = task2 >>= (@?= 783685719679632)
