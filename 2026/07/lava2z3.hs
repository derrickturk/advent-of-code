{-# LANGUAGE OverloadedStrings #-}

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Set as S

import qualified FemtoParsec as P

type Name = T.Text

type Coord = (Int, Int)

type Delta = (Int, Int)

data Loc
  = IsAt Coord
  | IsAtFrom Delta Name
  | IsBetween Name Name
  deriving Show

names :: [(Name, Loc)] -> S.Set Name
names = foldl' (flip f) S.empty where
  f (name, IsAt _) = S.insert name
  f (name, IsAtFrom _ other) = S.insert name . S.insert other
  f (name, IsBetween other1 other2) =
    S.insert name . S.insert other1 . S.insert other2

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

toZ3 :: [(Name, Loc)] -> T.Text
toZ3 prog = T.concat (declares <> asserts <> ["(check-sat)\n(get-model)\n"]) where
  declares = 
    [ "(declare-const " <> n <> "_x Real)\n" <>
      "(declare-const " <> n <> "_y Real)\n"
    | n <- S.toList $ names prog
    ]
  asserts :: [T.Text]
  asserts = toAssert <$> prog
  toAssert (name, IsAt (x, y)) =
    "(assert (= " <> name <> "_x " <> T.pack (show x) <> "))\n" <>
    "(assert (= " <> name <> "_y " <> T.pack (show y) <> "))\n"
  toAssert (name, IsAtFrom (a, b) other) =
    "(assert (= (- " <> name <> "_x " <> other <> "_x) " <> T.pack (show a) <> "))\n" <>
    "(assert (= (- " <> name <> "_y " <> other <> "_y) " <> T.pack (show b) <> "))\n"
  toAssert (name, IsBetween other1 other2) =
    "(assert (= " <> name <> "_x (/ (+ " <> other1 <> "_x " <> other2 <> "_x) 2)))\n" <>
    "(assert (= " <> name <> "_y (/ (+ " <> other1 <> "_y " <> other2 <> "_y) 2)))\n"

main :: IO ()
main = do
  Just prog <- P.parseStdin $ P.some $ P.lexeme' locP
  TIO.putStr $ toZ3 prog
