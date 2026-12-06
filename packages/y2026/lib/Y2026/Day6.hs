module Y2026.Day6 (task1) where

import Data.List.Extra (sortOn, splitOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Vector (Vector)

import Data.Char qualified as Char
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Lib.Input qualified as Input


task1 :: IO Int
task1 = findMiddle . enrich . mconcat . fmap parseLine . lines <$> Input.read "day6"


parseLine :: String -> Map Int (Set Int)
parseLine s = Map.singleton num connections
  where
    num = read $ takeWhile Char.isDigit s
    connections =
        Set.fromList
            $ fmap read
            $ splitOn ","
            $ drop 1
            $ dropWhile Char.isDigit s


enrich :: Map Int (Set Int) -> Map Int (Set Int)
enrich m = Map.foldlWithKey' go m m
  where
    go acc num connections =
        foldr
            ( \curr acc' ->
                Map.insertWith Set.union curr (Set.singleton num) acc'
            )
            acc
            connections


findMiddle :: Map Int (Set Int) -> Int
findMiddle m = case corner of
    Nothing -> mempty
    Just (c, nbrs) -> go (Set.toList nbrs) [] [c] []
  where
    corner = fmap NonEmpty.head . nonEmpty . sortOn (Set.size . snd) . Map.toList $ m
    go :: [Int] -> [Int] -> [Int] -> [Int] -> [Int]
    go neighbors lowerDiag middleDiag upperDiag =
        let neighborMap = Map.fromList $ (\n -> (n, lookupNeighbors n m)) <$> neighbors
            neighborsWithMatchingNeighbors = filter (\(nbr, nnbrs) ->  $ Map.elems $ Map.delete nbr neighborMap) $ Map.toList neighborMap
        in  undefined


lookupNeighbors :: Int -> Map Int (Set Int) -> Set Int
lookupNeighbors nbr m = case Map.lookup nbr m of
    Nothing -> error $ "Neighbor missing from adjacency map: " <> show nbr
    Just nnbrs -> nnbrs


type Grid = Map Pos Int


type Pos = (Int, Int)
