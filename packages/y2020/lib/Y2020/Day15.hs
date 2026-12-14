module Y2020.Day15
    ( task1
    , task2
    , computeTask1
    , computeTask2
    , parsedInput
    )
where

import Control.Monad.ST (ST, runST)
import Data.Foldable (foldlM, toList)
import Data.Sequence (Seq (..))
import Data.Vector.Unboxed.Mutable (MVector)
import Lib.Util (split)

import Data.Sequence qualified as Seq
import Data.Vector.Unboxed.Mutable qualified as V

import Lib.Input qualified as Input


----------------

-- * Boilerplate


----------------

task1 :: IO Int
task1 = computeTask1 <$> parsedInput


task2 :: IO Int
task2 = computeTask2 <$> parsedInput


-- * Work


computeTask1 :: Seq Int -> Int
computeTask1 = computeV 2020


computeTask2 :: Seq Int -> Int
computeTask2 = computeV 30000000


-- | Unboxed, mutable vector solution
computeV :: Int -> Seq Int -> Int
computeV limit (toList -> initial) = runST $ do
    vector <- V.new limit
    mapM_ (uncurry $ V.write vector) $ zip (init initial) [1 ..]
    foldlM (stepV vector) (last initial) [length initial .. limit - 1]


stepV :: MVector s Int -> Int -> Int -> ST s Int
stepV vector num counter = do
    lastCount <- V.read vector num
    V.write vector num counter
    if lastCount == 0 then pure 0 else pure $ counter - lastCount


-- * Input


parseInput :: String -> Seq Int
parseInput = Seq.fromList . fmap read . split ','


parsedInput :: IO (Seq Int)
parsedInput = parseInput <$> Input.read "day15"
