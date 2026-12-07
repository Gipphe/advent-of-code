module Y2026.Day7 (task1) where

import Control.Applicative (asum)
import Data.List.Extra (trim)
import Data.Map.Strict (Map)
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Void (Void)
import Text.Megaparsec (Parsec, errorBundlePretty, parse, sepBy, some, (<|>))
import Text.Megaparsec.Char (char, digitChar, letterChar, newline, string)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Lib.Input qualified as Input


task1 :: IO String
task1 =
    renderPos
        . findShovel
        . either (error . ("Failed parse: " <>) . errorBundlePretty) id
        . parse parser ""
        . trim
        <$> Input.read "day7.example"


-- | Work backwards from the shovel to a 'Position' description. That way we
-- have a full tree of positions leading to the shovel.
findShovel :: Map Label (Set Description) -> Pos
findShovel descriptions = go shovel []
  where
    shovel = fromJust (error "Found no shovel") $ Map.lookup Shovel descriptions
    go curr acc = case Map.lookup curr descriptions of
        Nothing -> []
        Just descs -> partitionDescs


partitionDescs = foldr ()


parser :: Parser (Map Label (Set Description))
parser =
    Map.fromListWith Set.union
        . fmap
            ( \(label, description) ->
                (label, Set.singleton description)
            )
        <$> sepBy descriptionP newline


descriptionP :: Parser (Label, Description)
descriptionP = do
    label <- labelP
    _ <- string " is "
    (label,) <$> descriptionKindP


descriptionKindP :: Parser Description
descriptionKindP =
    asum
        [ betweenP
        , positionP
        , relativeP
        ]


betweenP :: Parser Description
betweenP = do
    _ <- string "between "
    labelA <- labelP
    _ <- string " and "
    labelB <- labelP
    pure $ Between labelA labelB


positionP :: Parser Description
positionP = do
    _ <- string "at "
    y <- read <$> some digitChar
    _ <- char ','
    x <- read <$> some digitChar
    pure $ Position (y, x)


relativeP :: Parser Description
relativeP = do
    ySign <- signP
    y <- read <$> some digitChar
    _ <- char ','
    xSign <- signP
    x <- read <$> some digitChar
    _ <- string " from "
    from <- labelP
    pure $ Relative (ySign * y, xSign * x) from


signP :: Parser Int
signP = (char '-' *> pure (-1)) <|> (char '+' *> pure 1)


labelP :: Parser Label
labelP = (string "SHOVEL" *> pure Shovel) <|> (Letter <$> some letterChar)


type Parser = Parsec Void String


-- | (y, x)
type Pos = (Int, Int)


renderPos :: Pos -> String
renderPos (y, x) = show y <> "," <> show x


data Label
    = Letter String
    | Shovel
    deriving stock (Eq, Ord, Show)


data Description
    = Position Pos
    | Relative Pos Label
    | Between Label Label
    deriving stock (Eq, Ord, Show)
