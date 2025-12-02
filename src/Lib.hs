module Lib
    ( main
    ) where

import Data.Foldable (sequenceA_)
import Data.List (intersperse)
import Data.Map.Strict (Map)
import System.Environment (getArgs)
import Y2025 (y2025)

import Data.Map.Strict qualified as M
import Data.Set qualified as S

import Args (Selection, daySelection, evalSelection, parseArgs, yearSelection)
import Y2020 (y2020)
import Y2021 (y2021)
import Y2022 (y2022)
import Y2023 (y2023)


main :: IO ()
main = do
    args <- parseArgs <$> getArgs
    case args of
        Left err -> error err
        Right opts ->
            let
                selection = evalSelection (yearSelection opts)
                selectedYears =
                    if S.size selection == 0 then
                        years
                    else
                        M.restrictKeys
                            years
                            (evalSelection (yearSelection opts))
            in
                sequenceA_
                    $ intersperse (putStrLn "\n---------------\n")
                        . fmap ($ daySelection opts)
                        . M.elems
                    $ selectedYears


years :: Map Int (Selection -> IO ())
years = M.fromList [(2020, y2020), (2021, y2021), (2022, y2022), (2023, y2023), (2025, y2025)]
