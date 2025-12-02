module Y2025
    ( y2025
    )
where

import Args (Selection)
import Y2025.Day1 (someDay1)
import Y2025.Day2 (someDay2)
import Year (runYear)


y2025 :: Selection -> IO ()
y2025 =
    runYear
        2025
        [ someDay1
        , someDay2
        ]
