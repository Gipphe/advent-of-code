module Unit.Y2026.Day6 (unit_task1) where

import Test.Tasty.HUnit (Assertion, (@?=))

import Y2026.Day6 (task1)


unit_task1 :: Assertion
unit_task1 = task1 >>= (@?= 0)
