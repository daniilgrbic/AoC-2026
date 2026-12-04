import Data.List (find)
import Data.Maybe (fromMaybe, fromJust)

chunksOf :: [a] -> Int -> [[a]]
chunksOf [] _ = []
chunksOf code n =
  let (chunk, rest) = splitAt n code
  in chunk : chunksOf rest n

head' :: String -> Char
head' [] = '?'
head' (x:xs) = x

tail' :: String -> String
tail' [] = []
tail' (x:xs) = xs

zipN :: [String] -> [String]
zipN lists = map head' lists : zipN (map tail' lists)

valid' :: Char -> String -> Bool
valid' ch [] = True
valid' ch (x:xs)
  | x == ch || x == '?' = valid' ch xs
  | otherwise           = False

valid :: String -> Bool
valid [] = True
valid (x:xs) = case x of
  '?' -> valid xs
  ch  -> valid' ch xs

checkLength :: String -> Int -> Bool
checkLength code n =
  let chunks = chunksOf code n
      columns = take n (zipN chunks)
  in all valid columns

solve :: String -> Int
solve code = fromJust (find (\n -> checkLength code n) [1..])

main :: IO ()
main = do
  input <- getContents
  let codes = lines input
      lengths = map (solve) codes
  print (sum lengths)
  let fullCode = filter (/= '\n') input
      length = solve fullCode
  print length
