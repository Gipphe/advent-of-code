module Y2022
    ( y2022
    ) where

import Args (Selection)
import Y2022.Day1 (someDay1)
import Y2022.Day2 (someDay2)
import Y2022.Day3 (someDay3)
import Y2022.Day4 (someDay4)
import Y2022.Day5 (someDay5)
import Y2022.Day6 (someDay6)
import Y2022.Day7 (someDay7)
import Y2022.Day8 (someDay8)
import Year (runYear)


y2022 :: Selection -> IO ()
y2022 =
    runYear
        2022
        [ someDay1
        , someDay2
        , someDay3
        , someDay4
        , someDay5
        , someDay6
        , someDay7
        , someDay8
        ]
