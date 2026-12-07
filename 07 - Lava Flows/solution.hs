import Data.Function ((&))
import Data.Map (Map)

import qualified Data.Map as Map

data Position
  = Exact Int Int
  | Between String String
  | From String Int Int
  deriving Show

type Entries = Map String Position

parseEntry :: [String] -> (String, Position)
parseEntry [self, "is", "at", x, y] = (self, Exact (read x) (read y))
parseEntry [self, "is", dx, dy, "from", ref] = (self, From ref (read dx) (read dy))
parseEntry [self, "is", "between", a, "and", b] = (self, Between a b)

position :: Entries -> String -> (Int, Int)
position entries key =
  case Map.lookup key entries of
    Just (Exact x y) -> (x, y)
    Just (Between a b) ->
      let (xa, ya) = position entries a
          (xb, yb) = position entries b
      in ((xa + xb) `div` 2, (ya + yb) `div` 2)
    Just (From other dx dy) ->
      let (x, y) = position entries other
      in (x + dx, y + dy)

split :: String -> [String]
split = words . map (\c -> if c == ',' then ' ' else c)

main :: IO()
main = do
  input <- getContents
  let entries = 
        input
          & filter (/= '+')
          & lines
          & map split
          & map parseEntry
          & Map.fromList
  print (position entries "SHOVEL")
