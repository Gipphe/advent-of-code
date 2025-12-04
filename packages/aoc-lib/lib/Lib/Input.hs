module Lib.Input (read) where

import Prelude hiding (read)


read :: FilePath -> IO String
read day = readFile $ "input/" <> day <> ".txt"
