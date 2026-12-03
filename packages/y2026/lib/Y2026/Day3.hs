module Y2026.Day3 (task1) where


task1 :: IO Int
task1 =
    findSquares
        . fmap Vec.fromList
        . Vec.fromList
        . fmap (fmap parsePos)
        . lines
        <$> Input.read "day3"


findSquares :: Grid -> Vec Square
findSquares xs =
    mapMaybe
        (\(y, row) -> mapMaybe (\(x, cell) -> findSquare x y xs cell) $ zip [0 ..] row)
        $ zip [0 ..] xs


findSquare :: Int -> Int -> Grid -> Maybe Square


findSquare x y


data Square = Square
    { origin :: (Int, Int)
    , height :: Int
    , width :: Int
    }


type Grid = Vec (Vec Pos)


data Pos
    = Tree
    | Ground


parsePos :: Char -> Pos
parsePos '#' = Tree
parsePos _ = Ground
