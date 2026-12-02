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

main :: IO ()
main = do
  prog <- getLine
  print $ runProgram prog waypoints
