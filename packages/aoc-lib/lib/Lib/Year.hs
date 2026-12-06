module Lib.Year
    ( runYear
    )
where

import Data.List (intersperse)
import Data.Time.Clock.POSIX (getPOSIXTime)

import Data.Map.Strict qualified as M
import Data.Set qualified as S

import Lib.Args (Selection, evalSelection)
import Lib.Day (SomeDay, runSomeDay, someDayNumber)


runYear :: Int -> [SomeDay] -> Selection -> IO ()
runYear year days daySelection = do
    putStrLn $ "## Year " <> show year
    startTime <- getPOSIXTime
    sequence_ $ intersperse (putStrLn "\n") $ runSomeDay <$> selectedDays
    endTime <- getPOSIXTime
    putStrLn
        $ "\n\nTook "
            <> show (endTime - startTime)
            <> " to run year "
            <> show year
  where
    selection = evalSelection daySelection
    selectedDays =
        if S.size selection == 0
            then
                days
            else
                M.elems
                    $ M.restrictKeys
                        (M.fromList $ fmap (\d -> (someDayNumber d, d)) days)
                        (evalSelection daySelection)
