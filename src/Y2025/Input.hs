module Y2025.Input
    ( day1Input
    , day1ExampleInput
    , day2
    , day2Example
    ) where

import Data.FileEmbed (embedStringFile)


day1Input :: String
day1Input = $(embedStringFile "input/2025/day1.txt")


day1ExampleInput :: String
day1ExampleInput = $(embedStringFile "input/2025/day1.example.txt")


day2 :: String
day2 = $(embedStringFile "input/2025/day2.txt")


day2Example :: String
day2Example = $(embedStringFile "input/2025/day2.example.txt")
