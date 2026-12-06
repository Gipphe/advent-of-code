module Y2026.Day6 (task1) where

import Data.List.Extra (sortOn, splitOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Debug.Trace (traceShowId)
import Lib.Util (traceShowLabelId)

import Data.Char qualified as Char
import Data.List qualified as List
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


-- | Find the middle by walking diagonally from one of the corners, and then
-- picking the middle point of that diagonal.
--
-- This is based on the logic that a corner has 2 neighbors, and each of those
-- neighbors share 2 other cells, one of them being the initial corner. Pick
-- the non-corner cell, and repeat this loop until the chosen cell only has 2
-- neighbors again, meaning we've hit the opposing corner. Now with this list
-- of cells along the diagonal, the middle cell in the list is the middle of
-- the grid.
findMiddle :: Map Int (Set Int) -> Int
findMiddle m = case corner of
    Nothing -> error $ "Missing corner"
    Just (c, nbrs) -> getMiddle $ go (mkMap nbrs) (c :| [])
  where
    corner =
        fmap NonEmpty.head
            . nonEmpty
            . sortOn (Set.size . snd)
            . Map.toList
            $ m
    go :: Map Int (Set Int) -> NonEmpty Int -> NonEmpty Int
    go neighbors diag =
        let neighborMap = Map.map (`Set.difference` Set.fromList (NonEmpty.toList diag)) $ traceShowId neighbors
            neighborsWithMatchingNeighbors =
                flip filter (Map.toList neighborMap) \(nbr, nnbrs) ->
                    any
                        ( (== 1)
                            . Set.size
                            . traceShowLabelId "neibor intersection: "
                            . Set.intersection nnbrs
                            . traceShowLabelId "neighborMapElems: "
                        )
                        $ Map.elems
                        $ Map.delete nbr neighborMap
        in  case neighborsWithMatchingNeighbors of
                [(_, anbrs), (_, bnbrs)] ->
                    let nextDiag =
                            fmap NonEmpty.head
                                $ nonEmpty
                                $ Set.toList
                                $ Set.filter (`List.notElem` diag)
                                $ Set.intersection anbrs bnbrs
                    in  case nextDiag of
                            Nothing ->
                                error "No next diagonal found"
                            Just d ->
                                go (mkMap $ lookupNeighbors d m) (NonEmpty.cons d diag)
                [] -> diag
                xs ->
                    error $ "Found fewer or more than 2 neighbors with matching neighbors: " <> show xs

    getMiddle xs = xs NonEmpty.!! (length xs `div` 2)

    mkMap nbrs =
        Map.fromList
            $ (\nbr -> (nbr, lookupNeighbors nbr m))
                <$> Set.toList nbrs

    lookupNeighbors nbr m' = case Map.lookup nbr m' of
        Nothing -> error $ "Neighbor missing from adjacency map: " <> show nbr
        Just nnbrs -> nnbrs
