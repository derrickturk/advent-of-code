import Data.Foldable (find)
import Data.Maybe (fromJust)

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

main :: IO ()
main = do
  input <- getContents
  let barcodes = lines input
  let bigBarcode = concat barcodes
  print $ sum $ length . fromJust . shortestPattern <$> barcodes
  print bigBarcode
  -- too big!
