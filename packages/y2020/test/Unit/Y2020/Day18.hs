module Unit.Y2020.Day18 where

import Test.Tasty.HUnit

import Y2020.Day18


unit_Day18_task1 :: Assertion
unit_Day18_task1 = task1 >>= (@?= 800602729153)


unit_Day18_task2 :: Assertion
unit_Day18_task2 = task2 >>= (@?= 92173009047076)
