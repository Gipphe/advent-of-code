module Y2026.Day3 (task1) where

import Control.Monad ((>=>))
import Data.Vector (Vector)

import Data.Vector qualified as Vector
import Lib.Input qualified as Input


task1 :: IO Int
task1 =
    length
        . findSquares
        . fmap Vector.fromList
        . Vector.fromList
        . fmap (fmap parsePos)
        . lines
        <$> Input.read "day3"


findSquares :: Grid -> [Square]
findSquares xs = mconcat $ flip mapGrid xs \y x cell -> case cell of
    Ground -> []
    Tree -> findSquare y x xs


findSquare :: Int -> Int -> Grid -> [Square]
findSquare y x grid = go maxSquareSize []
  where
    go size acc
        | size <= 0 = acc
        | otherwise =
            let newY = y + size
                newX = x + size
            in  case (gridGet y newX grid, gridGet newY x grid, gridGet newY newX grid) of
                    (Just Tree, Just Tree, Just Tree) ->
                        go (size - 1) (Square (newY, newX) size : acc)
                    (Nothing, _, _) ->
                        error
                            $ "Failed with coords "
                                <> show y
                                <> ", "
                                <> show newX
                                <> " with grid "
                                <> show grid
                    _ ->
                        go (size - 1) acc
    sizeY = Vector.length grid - 1
    sizeX = subtract 1 $ Vector.length $ Vector.head grid
    remainingY = sizeY - y
    remainingX = sizeX - x
    maxSquareSize = min remainingX remainingY


findRotatedSquares :: Int -> Int -> Grid -> [Square]
findRotatedSquares y x grid = go maxSquareSize []
  where
    go size acc
        | size <= 0 = acc
        | otherwise =
            let newY = y 
    sizeY = Vector.length grid - 1
    sizeX = subtract 1 $ Vector.length $ Vector.head grid
    remainingX = max (sizeX - x) x
    remainingY = max (sizeY - y) y
    maxSquareSize = min remainingX remainingY


data Square = Square
    { origin :: (Int, Int)
    , size :: Int
    }
    deriving stock (Show)


type Grid = Vector (Vector Pos)


gridGet :: Int -> Int -> Grid -> Maybe Pos
gridGet y x = (Vector.!? y) >=> (Vector.!? x)


mapGrid :: (Int -> Int -> Pos -> a) -> Grid -> [a]
mapGrid f =
    foldMap (uncurry \y -> fmap (uncurry \x -> f y x))
        . zip [0 ..]
        . fmap (zip [0 ..] . Vector.toList)
        . Vector.toList


data Pos
    = Tree
    | Ground
    deriving stock (Show)


parsePos :: Char -> Pos
parsePos '#' = Tree
parsePos _ = Ground
