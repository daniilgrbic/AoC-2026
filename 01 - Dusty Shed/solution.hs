import qualified Data.Map.Strict as Map
import qualified Data.List as List

type Counter = Map.Map Int Int

counter' :: [Int] -> Counter -> Counter
counter' [] m = m
counter' (x:xs) m = counter' xs (Map.insertWith (+) x 1 m)

counter :: [Int] -> Counter
counter xs = counter' xs Map.empty

main :: IO ()
main = do
  input <- getContents
  let numbers = map read (lines input) :: [Int]

  let ascendingFrequencies = List.sort [(v, k) | (k, v) <- Map.toList (counter numbers)]
  print (foldl1 (*) [v | (k, v) <- take 3 ascendingFrequencies])

  let descendingFrequencies = List.reverse ascendingFrequencies
  print (foldl1 (*) [v | (k, v) <- take 3 descendingFrequencies])
