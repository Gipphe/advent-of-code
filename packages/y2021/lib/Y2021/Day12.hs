module Y2021.Day12
    ( task1
    , computeTask1
    , parsedInput
    )
where

import Data.Bifunctor (bimap)
import Data.Char (isUpper)
import Data.Map.Strict (Map, (!))
import Data.Set (Set)

import Data.Map.Strict qualified as M
import Data.Set qualified as S

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


computeTask1 :: Map Cave [Cave] -> Int
computeTask1 m = findEnd mempty m $ m ! Start


findEnd :: Set Cave -> Map Cave [Cave] -> [Cave] -> Int
findEnd _ _ [] = 0
findEnd visited m caves =
    ends + findEnd (visited <> S.fromList smallCaves) m withoutSmallVisitedCaves
  where
    upcomingCaves =
        filter (/= Start) $ foldl' (\acc c -> (m ! c) <> acc) [] caves
    (ends, notEnd) = countNothings upcomingCaves
    withoutSmallVisitedCaves = filter (`S.notMember` visited) notEnd
    smallCaves = filter isSmallCave withoutSmallVisitedCaves
    countNothings =
        foldl'
            ( \(n, acc) -> \case
                End -> (n + 1, acc)
                x -> (n, x : acc)
            )
            (0 :: Int, [])


data Cave
    = Start
    | SmallCave String
    | BigCave String
    | End
    deriving stock (Eq, Ord)


isSmallCave :: Cave -> Bool
isSmallCave (SmallCave _) = True
isSmallCave _ = False


parsedInput :: IO (Map Cave [Cave])
parsedInput = parseRelations <$> Input.read "day12"


parseRelations :: String -> Map Cave [Cave]
parseRelations = foldl' go mempty . fmap parseRelation . lines
  where
    go m (c1, c2) = M.insertWith (<>) c1 [c2] $ M.insertWith (<>) c2 [c1] m


parseRelation :: String -> (Cave, Cave)
parseRelation = bimap parseCave parseCave . span (/= '-')


parseCave :: String -> Cave
parseCave "start" = Start
parseCave "end" = End
parseCave s
    | all isUpper s = BigCave s
    | otherwise = SmallCave s
