module Unit.Y2026.Day2 (unit_task1, unit_task2) where

import Test.Tasty.HUnit (Assertion, (@?=))

import Y2026.Day2 (task1, task2)


unit_task1 :: Assertion
unit_task1 = task1 >>= (@?= 3790)


unit_task2 :: Assertion
unit_task2 = task2 >>= (@?= 6409)
