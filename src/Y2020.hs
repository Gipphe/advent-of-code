module Y2020
    ( y2020
    ) where

import Args (Selection)
import Y2020.Day1
import Y2020.Day10
import Y2020.Day11
import Y2020.Day12
import Y2020.Day13
import Y2020.Day14
import Y2020.Day15
import Y2020.Day16
import Y2020.Day17
import Y2020.Day18
import Y2020.Day19
import Y2020.Day2
import Y2020.Day3
import Y2020.Day4
import Y2020.Day5
import Y2020.Day6
import Y2020.Day7
import Y2020.Day8
import Y2020.Day9
import Year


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
