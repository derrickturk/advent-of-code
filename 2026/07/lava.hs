{-# LANGUAGE OverloadedStrings #-}

import qualified Data.Text as T
import qualified Data.Map.Strict as M
import Control.Monad.State (State, gets, modify, runState, evalState)

import qualified FemtoParsec as P
import GHC.Internal.TH.Lib (unsafe)

type Name = T.Text

type Coord = (Int, Int)

type Delta = (Int, Int)

data Loc
  = IsAt Coord
  | IsAtFrom Delta Name
  | IsBetween Name Name
  deriving Show

type WorldLocs = M.Map Name Loc

type WorldCoords = M.Map Name Coord

(.+.) :: Coord -> Delta -> Coord
(x, y) .+. (a, b) = (x + a, y + b)

(.|.) :: Coord -> Coord -> Coord
(x1, y1) .|. (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

coords :: WorldLocs -> Name -> State WorldCoords Coord
coords locs name = do
  cached <- gets $ M.lookup name
  case cached of
    Just xy -> pure xy
    Nothing -> do
      xy <- eval locs (locs M.! name)
      modify $ M.insert name xy
      pure xy

eval :: WorldLocs -> Loc -> State WorldCoords Coord
eval _ (IsAt xy) = pure xy
eval locs (IsAtFrom delta src) = do
  xy <- coords locs src
  pure $ xy .+. delta
eval locs (IsBetween src1 src2) = do
  xy1 <- coords locs src1
  xy2 <- coords locs src2
  pure $ xy1 .|. xy2

nameP :: P.Parser Name
nameP = P.letters

coordP :: P.Parser Coord
coordP = (,) <$> P.unsignedIntNum <*> ("," *> P.unsignedIntNum)

deltaP :: P.Parser Delta
deltaP = (,) <$> P.intNum <*> ("," *> P.intNum)

locP :: P.Parser (Name, Loc)
locP = do
  name <- nameP
  " is "
  loc <- IsAt <$> ("at " *> coordP)
     P.<|> IsAtFrom <$> deltaP <*> (" from " *> nameP)
     P.<|> IsBetween <$> ("between " *> nameP) <*> (" and " *> nameP)
  pure (name, loc)

main :: IO ()
main = do
  Just prog <- P.parseStdin $ P.some $ P.lexeme' locP
  print $ evalState (coords (M.fromList prog) "SHOVEL") M.empty
  -- lol, lmao even
  -- print $ evalState (coords (M.fromList prog) "X") M.empty
