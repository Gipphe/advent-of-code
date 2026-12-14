module Unit.Y2020.Day19 where

import Test.Tasty.HUnit

import Y2020.Day19


unit_Day19_task1 :: Assertion
unit_Day19_task1 = task1 >>= (@?= 279)


unit_Day19_task2 :: Assertion
unit_Day19_task2 = task2 >>= (@?= 384)
