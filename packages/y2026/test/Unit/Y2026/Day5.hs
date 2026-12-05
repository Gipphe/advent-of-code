{-# OPTIONS_GHC -Wno-missing-export-lists #-}

module Unit.Y2026.Day5 where

import Test.Tasty.HUnit (Assertion, (@?=))

import Y2026.Day5 (Button (..), execButton, task1, task2, toOctal)


unit_task1 :: Assertion
unit_task1 = task1 >>= (@?= 17816)


unit_task2 :: Assertion
unit_task2 = task2 >>= (@?= 8962227)


unit_execButton_Append :: Assertion
unit_execButton_Append = execButton (Append 1) 1 @?= 11


unit_execButton_Div :: Assertion
unit_execButton_Div = execButton (Div 3) 5 @?= 1


unit_execButton_Mult :: Assertion
unit_execButton_Mult = execButton (Mult 3) 5 @?= 15


unit_execButton_Replace :: Assertion
unit_execButton_Replace = execButton (Replace 2 3) 1234 @?= 1334


unit_execButton_Oct :: Assertion
unit_execButton_Oct = execButton Oct 123 @?= 173


unit_execButton_Backspace :: Assertion
unit_execButton_Backspace = execButton Backspace 127 @?= 12


unit_toOctal_1_to_1 :: Assertion
unit_toOctal_1_to_1 = toOctal 1 @?= 1


unit_toOctal_7_to_7 :: Assertion
unit_toOctal_7_to_7 = toOctal 7 @?= 7


unit_toOctal_8_to_10 :: Assertion
unit_toOctal_8_to_10 = toOctal 8 @?= 10
