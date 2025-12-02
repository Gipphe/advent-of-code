module Y2020
    ( y2020
    ) where

import Args (Selection)
import Y2020.Day1 (someDay1)
import Y2020.Day10 (someDay10)
import Y2020.Day11 (someDay11)
import Y2020.Day12 (someDay12)
import Y2020.Day13 (someDay13)
import Y2020.Day14 (someDay14)
import Y2020.Day15 (someDay15)
import Y2020.Day16 (someDay16)
import Y2020.Day17 (someDay17)
import Y2020.Day18 (someDay18)
import Y2020.Day19 (someDay19)
import Y2020.Day2 (someDay2)
import Y2020.Day3 (someDay3)
import Y2020.Day4 (someDay4)
import Y2020.Day5 (someDay5)
import Y2020.Day6 (someDay6)
import Y2020.Day7 (someDay7)
import Y2020.Day8 (someDay8)
import Y2020.Day9 (someDay9)
import Year (runYear)


y2020 :: Selection -> IO ()
y2020 =
    runYear
        2020
        [ someDay1
        , someDay2
        , someDay3
        , someDay4
        , someDay5
        , someDay6
        , someDay7
        , someDay8
        , someDay9
        , someDay10
        , someDay11
        , someDay12
        , someDay13
        , someDay14
        , someDay15
        , someDay16
        , someDay17
        , someDay18
        , someDay19
        ]
