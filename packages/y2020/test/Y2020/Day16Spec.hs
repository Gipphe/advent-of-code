module Y2020.Day16Spec where

import Test.Tasty.HUnit

import Y2020.Day16


unit_Day16_task1 :: Assertion
unit_Day16_task1 = task1 >>= (@?= 23044)


unit_Day16_task2 :: Assertion
unit_Day16_task2 = task2 >>= (@?= 3765150732757)
