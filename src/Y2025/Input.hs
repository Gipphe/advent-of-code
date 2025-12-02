module Y2025.Input (day1Input, day1ExampleInput) where

import Data.FileEmbed (embedStringFile)


day1Input :: String
day1Input = $(embedStringFile "input/2025/day1.txt")


day1ExampleInput :: String
day1ExampleInput = $(embedStringFile "input/2025/day1.example.txt")
