{-# LANGUAGE UndecidableInstances #-}

module Lib.Grid
    ( Grid
    , getGrid
    , lookup
    , fromList
    , size
    , map
    ) where

import Data.Vector.Generic (Vector, (!?))
import Prelude hiding (lookup, map)

import Data.Vector.Generic qualified as V


newtype Grid v a = Grid {getGrid :: v (v a)}


instance (Griddable v a, Show a) => Show (Grid v a) where
    show (Grid g) = unlines $ mconcat . fmap show . V.toList <$> V.toList g


type Griddable v a = (Vector v a, Vector v (v a))


lookup :: (Griddable v a) => Int -> Int -> Grid v a -> Maybe a
lookup y x (Grid grid) = (!? x) =<< (grid !? y)
{-# INLINEABLE lookup #-}


fromList :: (Griddable v a) => [[a]] -> Grid v a
fromList =
    Grid
        . V.fromList
        . fmap V.fromList
        . fst
        . foldl'
            limit
            ([], maxBound)
  where
    limit (acc, len) xs
        | xlen < len = (xs : fmap (take xlen) acc, xlen)
        | otherwise = (take len xs : acc, len)
      where
        xlen = length xs
{-# INLINEABLE fromList #-}


size :: (Griddable v a) => Grid v a -> (Int, Int)
size (Grid g) = (V.length g, V.length $ V.head g)
{-# INLINEABLE size #-}


map :: (Griddable v a, Griddable v b) => (a -> b) -> Grid v a -> Grid v b
map f = Grid . V.map (V.map f) . getGrid
{-# INLINEABLE map #-}
