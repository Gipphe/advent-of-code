module Y2021.Day11
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Data.Char (digitToInt)
import Data.Map.Strict (Map)
import Lib.Types (Point (..))

import Data.Map.Strict qualified as M
import Data.Set qualified as S

import Lib.Input qualified as Input


task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


computeTask1 :: OctoGrid -> Int
computeTask1 g = fst $ foldl' go (0, g) [1 :: Int .. 100]
  where
    go (flashes, m) _ = let (n, m') = iterateOctos m in (flashes + n, m')


computeTask2 :: OctoGrid -> Int
computeTask2 = go 1
  where
    go :: Int -> OctoGrid -> Int
    go rounds g =
        let (!n, !g') = iterateOctos g
        in  if n /= 100 then go (rounds + 1) g' else rounds


iterateOctos :: OctoGrid -> (Int, OctoGrid)
iterateOctos = resetOctos . flashOctos . incOctos


flashOctos :: OctoGrid -> OctoGrid
flashOctos g = flash g . filterFlashing $ M.toList g
  where
    filterFlashing = fmap fst . filter ((== 10) . octoLevel . snd)
    flash :: OctoGrid -> [Point] -> OctoGrid
    flash g' [] = g'
    flash g' ps = foldl' go g' ps
    go m i = flash incedNeighs flashingNeighs
      where
        neigh = filter (`M.member` m) $ neighbours i
        incedNeighs = foldr (M.adjust incOcto) m neigh
        flashingNeighs =
            filterFlashing . M.toList . M.restrictKeys incedNeighs
                $ S.fromList
                    neigh


resetOctos :: OctoGrid -> (Int, OctoGrid)
resetOctos m =
    M.foldlWithKey'
        ( \(!n, !m') p o ->
            if octoFlashed o then (n + 1, M.insert p (Octo 0) m') else (n, m')
        )
        (0, m)
        m


neighbours :: Point -> [Point]
neighbours p =
    [ Point {py = py p + r', px = px p + c'}
    | r' <- [-1, 0, 1]
    , c' <- [-1, 0, 1]
    , not (r' == 0 && c' == 0)
    ]


incOctos :: OctoGrid -> OctoGrid
incOctos = M.map incOcto


parseInput :: String -> OctoGrid
parseInput =
    M.fromList
        . foldMap
            ( \(py, os) ->
                fmap (\(px, o) -> (Point {py, px}, o))
                    . zip [0 ..]
                    $ mkOcto
                        <$> os
            )
        . zip [0 ..]
        . filter (not . null)
        . lines


parsedInput :: IO OctoGrid
parsedInput = parseInput <$> Input.read "day11"


newtype Octo = Octo
    { octoLevel :: Int
    }


mkOcto :: Char -> Octo
mkOcto = Octo . max 0 . min 9 . digitToInt


incOcto :: Octo -> Octo
incOcto o = o {octoLevel = octoLevel o + 1}


octoFlashed :: Octo -> Bool
octoFlashed = (> 9) . octoLevel


type OctoGrid = Map Point Octo
