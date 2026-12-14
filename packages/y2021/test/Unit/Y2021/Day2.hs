module Unit.Y2021.Day2 where

import Test.Tasty.HUnit

import Y2021.Day2


unit_Day2_task1 :: Assertion
unit_Day2_task1 = task1 >>= (@?= 1947824)


unit_Day2_task2 :: Assertion
unit_Day2_task2 = task2 >>= (@?= 1813062561)
