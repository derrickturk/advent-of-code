{-# LANGUAGE OverloadedRecordDot #-}

import Control.Monad (guard)
import Data.Maybe (catMaybes)
import qualified Data.Set as S

data Forest = Forest
  { rows :: Int
  , cols :: Int
  , trees :: S.Set (Int, Int)
  } deriving Show

data Square = Square
  { topLeft :: (Int, Int)
  , sideLength :: Int
  } deriving Show

data Squerr = Squerr
  { top :: (Int, Int)
  , sideStep :: (Int, Int)
  } deriving Show

parseForest :: [String] -> Maybe Forest
parseForest = go 0 0 S.empty where
  go i maxJ trees [] = Just $ Forest i maxJ trees
  go i maxJ trees (row:rest) = do
    rowTrees <- parseRow i row
    go (i + 1) (maxJ `max` length row) (trees `S.union` rowTrees) rest
  parseRow i row = S.fromList . catMaybes
    <$> traverse (parseCell i) (zip [0..] row)
  parseCell i (j, '#') = Just $ Just (i, j)
  parseCell _ (_, '.') = Just Nothing
  parseCell _ (_, _) = Nothing

squares :: Forest -> [Square]
squares forest = do
  (i, j) <- S.elems forest.trees
  sideLength <- [1..min (forest.rows - i - 1) (forest.cols - j - 1)]
  guard $ S.member (i + sideLength, j) forest.trees
  guard $ S.member (i, j + sideLength) forest.trees
  guard $ S.member (i + sideLength, j + sideLength) forest.trees
  pure $ Square (i, j) sideLength

squerrs :: Forest -> [Squerr]
squerrs forest = do
  (i, j) <- S.elems forest.trees
  sideStep0 <- [1..forest.cols - j - 1]
  sideStep1 <- [0..forest.rows - i - 1] -- TODO be clever!
  let (i', j') = (i + sideStep1, j + sideStep0)
      (i'', j'') = (i' + sideStep0, j' - sideStep1)
      (i''', j''') = (i'' - sideStep1, j'' - sideStep0)
  guard $ S.member (i', j') forest.trees
  guard $ S.member (i'', j'') forest.trees
  guard $ S.member (i''', j''') forest.trees
  pure $ Squerr (i, j) (sideStep0, sideStep1)

main :: IO ()
main = do
  Just forest <- parseForest . lines <$> getContents
  print $ length $ squares forest
  print $ length $ squerrs forest
