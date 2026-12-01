import Data.Ord (Down(..), comparing)
import Data.List (sortBy)
import qualified Data.Map.Strict as M
import Text.Read (readMaybe)
import qualified Data.Ord as Data

parseIDs :: [String] -> Maybe [Int]
parseIDs = traverse readMaybe

withCounts :: Ord a => [a] -> [(a, Int)]
withCounts = M.toAscList . foldl' f M.empty
  where f :: Ord a => M.Map a Int -> a -> M.Map a Int
        f m k = M.alter g k m
        g :: Maybe Int -> Maybe Int
        g Nothing = Just 1
        g (Just n) = Just $ n + 1

leastCommon :: Ord a => Int -> [a] -> [a]
leastCommon n = take n
              . fmap fst
              . sortBy (comparing snd)
              . withCounts

mostCommon :: Ord a => Int -> [a] -> [a]
mostCommon n = take n
             . fmap fst
             . sortBy (comparing (Down . snd))
             . withCounts

main :: IO ()
main = do
  Just ids <- parseIDs . lines <$> getContents
  print $ product $ mostCommon 3 ids
  print $ product $ leastCommon 3 ids
