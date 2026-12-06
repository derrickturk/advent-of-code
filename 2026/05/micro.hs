import Numeric (showOct)
import qualified Data.Set as S

data Button
  = Num Int
  | TimesNum Int
  | DivNum Int
  | Subst Int Int
  | Oct
  | Bksp
  deriving (Show, Eq)

apply :: Button -> Int -> Int
apply (Num n) 0 = n
apply (Num n) m = m * 10 + n
apply (TimesNum n) m = m * n
apply (DivNum n) m = m `div` n
apply (Subst a b) m = undigits $ replace a b $ digits m
apply Oct m = read $ showOct m ""
apply Bksp m = m `div` 10

digits :: Int -> [Int]
digits n = case n `divMod` 10 of
  (0, m) -> [m]
  (n, m) -> digits n <> [m]

undigits :: [Int] -> Int
undigits = go 0 where
  go n [] = n
  go n (d:ds) = go (n * 10 + d) ds

replace :: Eq a => a -> a -> [a] -> [a]
replace _ _ [] = []
replace a b (x:xs)
  | a == x = b:replace a b xs
  | otherwise = x:replace a b xs

reachable1 :: [Button] -> S.Set Int -> S.Set Int
reachable1 buttons init = S.fromList $
  [ apply button val | val <- S.toList init, button <- buttons ]

reachableN :: [Button] -> Int -> Int -> S.Set Int
reachableN buttons n init = go n (S.singleton init) where
  go 0 set = set
  go n set = go (n - 1) $ reachable1 buttons set

reachableFourDigits :: [Button] -> Int -> S.Set Int
reachableFourDigits buttons init = go (S.singleton init) S.empty where
  go inits set
    | S.null inits = set
    | otherwise =
        let newSeen = set `S.union` inits
            newInits = (S.filter (<= 9999) (reachable1 buttons inits)
              `S.difference` newSeen)
         in go newInits newSeen

-- I don't feel like writing a parser, put yr input here for now
input :: [Button]
input = [Num 9, TimesNum 9, DivNum 2, Subst 1 9, Oct, Bksp]

main :: IO ()
main = do
  print $ sum $ S.toList $ reachableN input 3 0
  print $ sum $ S.toList $ reachableFourDigits input 0
