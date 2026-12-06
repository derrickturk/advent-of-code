import Data.Foldable (find)
import Data.Maybe (fromJust, isNothing)
import qualified Data.Set as S

patternMatch :: Char -> Char -> Bool
patternMatch _ '?' = True
patternMatch p b = p == b

match :: String -> String -> Bool
match pat barcode = all (uncurry patternMatch) $ zip (cycle pat) barcode

expandPatterns :: String -> [String]
expandPatterns [] = []
expandPatterns ('?':rest) = (pure <$> "roygbv")
  <> concatMap (\s -> fmap (:s) "roygbv") (expandPatterns rest)
expandPatterns (c:rest) = pure c : ((c:) <$> expandPatterns rest)

shortestPattern :: String -> Maybe String
shortestPattern barcode = find (`match` barcode) $ expandPatterns barcode

zipMaybe :: [a] -> [b] -> [(a, Maybe b)]
zipMaybe [] _ = []
zipMaybe (a:as) [] = (a, Nothing):zipMaybe as []
zipMaybe (a:as) (b:bs) = (a, Just b):zipMaybe as bs

constraintSolve :: String -> String -> Maybe String
constraintSolve barcode frag = constrain frag barcode
  where
    n = length frag
    constrain1 c Nothing = Just c
    constrain1 c (Just '?') = Just c
    constrain1 '?' (Just c) = Just c
    constrain1 c (Just d)
      | c == d = Just c
      | otherwise = Nothing
    constrain cons remaining =
      let z = zipMaybe cons remaining
       in if all (isNothing . snd) z
          then Just cons
          else do
            cons' <- traverse (uncurry constrain1) z
            constrain cons' $ drop n remaining

constraintSolveShortest :: String -> Maybe String
constraintSolveShortest barcode = go 1 where
  m = length barcode
  go n
    | n > m = Nothing
    | otherwise = case constraintSolve barcode (take n barcode) of
        Just pat -> Just pat
        Nothing -> go (n + 1)

main :: IO ()
main = do
  input <- getContents
  let barcodes = lines input
  let bigBarcode = concat barcodes
  print $ sum $ length . fromJust . shortestPattern <$> barcodes
  print $ sum $ length . fromJust . constraintSolveShortest <$> barcodes
  print $ length $ fromJust $ constraintSolveShortest bigBarcode
