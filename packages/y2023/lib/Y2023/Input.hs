{-# LANGUAGE TemplateHaskell #-}

module Y2023.Input
    ( day1
    , day1Example
    , day1Example2
    ) where


day1 :: IO String
day1 = readFile "input/day1.txt"


day1Example :: IO String
day1Example = readFile "input/day1.example.txt"


day1Example2 :: IO String
day1Example2 = readFile "input/day1.example2.txt"
