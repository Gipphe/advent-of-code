module Y2021
    ( y2021
    ) where

import Args (Selection)
import Y2021.Day1 (someDay1)
import Y2021.Day10 (someDay10)
import Y2021.Day11 (someDay11)
import Y2021.Day12 (someDay12)
import Y2021.Day2 (someDay2)
import Y2021.Day3 (someDay3)
import Y2021.Day4 (someDay4)
import Y2021.Day5 (someDay5)
import Y2021.Day6 (someDay6)
import Y2021.Day7 (someDay7)
import Y2021.Day8 (someDay8)
import Y2021.Day9 (someDay9)
import Year (runYear)


y2021 :: Selection -> IO ()
y2021 =
    runYear
        2021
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
        ]
