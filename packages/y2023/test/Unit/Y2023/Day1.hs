module Unit.Y2023.Day1 (unit_task1, unit_task2) where

import Test.Tasty.HUnit (Assertion, (@?=))

import Y2023.Day1 (task1, task2)


unit_task1 :: Assertion
unit_task1 = task1 >>= (@?= 54990)


unit_task2 :: Assertion
unit_task2 = task2 >>= (@?= 54473)
