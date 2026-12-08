import GHC.Float (int2Float)

reverseTriangle :: Int -> Int
reverseTriangle num = ceiling (sqrt(2.0*(int2Float num)+1/4)-1/2)

triangleSize :: Int -> Int
triangleSize n = (n * (n + 1)) `div` 2

findChar :: String -> Int -> Char
findChar seed num
  | 1 <= num && num <= length seed =
      seed !! (num - 1)
  | otherwise =
      let tnum = num - length seed
          row = reverseTriangle tnum
          offset = triangleSize row - tnum
          target = row + offset
      in findChar seed target

parseInput :: String -> (String, Int, Int)
parseInput input =
  let [[_, seed], [_, _, start], [_, _, length]] = map words . lines $ input
  in (seed, read start, read length)

main :: IO ()
main = do
  input <- getContents
  let (seed, start, length) = parseInput input
      start' = start + 100000000000000
  print (map (findChar seed) [start..(start+length-1)])
  print (map (findChar seed) [start'..(start'+length-1)])
