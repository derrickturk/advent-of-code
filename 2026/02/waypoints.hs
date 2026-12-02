{-# LANGUAGE LambdaCase #-}

import qualified Data.Map.Strict as M

waypoints :: [Char] 
waypoints = cycle "roygbv"

runStep :: Char -> [Char] -> (Int, [Char])
runStep next [] = (0, [])
runStep next (_:rest) = go 1 rest where
  go n wps@(c:cs)
    | c == next = (n, wps)
    | otherwise = go (n + 1) cs
  go n [] = (n, [])

runProgram :: [Char] -> [Char] -> Int
runProgram = go 0 where
  go n [] _ = n
  go n (i:is) wps = let (step, wps') = runStep i wps
                     in go (n + step) is wps'

farthestRanked :: Char -> [(Char, Int)]
farthestRanked c =
  zip (c:reverse (take 5 $ drop 1 $ dropWhile (/= c) waypoints)) [6, 5 .. 1]

programToCounts :: [Char] -> M.Map Char Int
programToCounts = foldl' f M.empty
  where f :: Ord a => M.Map a Int -> a -> M.Map a Int
        f m k = M.alter g k m
        g :: Maybe Int -> Maybe Int
        g Nothing = Just 1
        g (Just n) = Just $ n + 1

nextFarthest :: Char -> M.Map Char Int -> Maybe (Char, Int, M.Map Char Int)
nextFarthest c = go (farthestRanked c) where
  go [] m = Nothing
  go ((seek, cost):rest) m
    | M.member seek m = Just (seek, cost, decr seek m)
    | otherwise = go rest m
  decr = M.update (\case 1 -> Nothing; n -> Just (n - 1))

runProgramReordering :: [Char] -> [Char] -> Int
runProgramReordering = impl . programToCounts where
  impl :: M.Map Char Int -> [Char] -> Int
  impl = go 0
  go n _ [] = n
  go n is wps@(c:_)
    | M.null is = n
    | otherwise = case nextFarthest c is of
        Just (_, step, is') -> go (n + step) is' (drop step wps)
        Nothing -> n

main :: IO ()
main = do
  prog <- getLine
  print $ runProgram prog waypoints
  print $ runProgramReordering prog waypoints
