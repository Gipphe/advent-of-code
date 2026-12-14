module Unit.Y2020.Day14 where

import Test.Tasty.HUnit

import Y2020.Day14


unit_Day14_task1 :: Assertion
unit_Day14_task1 = task1 >>= (@?= 10885823581193)


unit_Day14_task2 :: Assertion
unit_Day14_task2 = task2 >>= (@?= 3816594901962)
