module Y2020.Day8Spec where

import Test.Tasty.HUnit

import Y2020.Day8


unit_Day8_task1 :: Assertion
unit_Day8_task1 = task1 >>= (@?= 2034)


unit_Day8_task2 :: Assertion
unit_Day8_task2 = task2 >>= (@?= 672)
