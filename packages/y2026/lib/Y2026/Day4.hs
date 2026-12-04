module Y2026.Day4 (task1) where


task1 :: IO Int
task1 = sum . fmap evaluatePattern . fmap parsePattern . lines <$> Input.get "day4"

shortestRepeating :: [Color]
shortestRepeating barcode
  | pattern `isPrefixOf` repeat '?' = 1
  | '?' `notElem` pattern 

parseColors :: String -> [Color]
parseColors = fmap parseColor


parseColor :: Char -> Color
parseColor = \case
    'r' -> Red
    'o' -> Orange
    'y' -> Yellow
    'g' -> Green
    'b' -> Blue
    'v' -> Violet
    _ -> Illegible


data Color
    = Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet
    | Illegible
