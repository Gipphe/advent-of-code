module Lib.Input (read) where

import Prelude hiding (read)


read :: String -> IO String
read day = readFile $ "input/" <> day <> ".txt"
