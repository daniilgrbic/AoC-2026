import Data.Function ((&))
import Data.List (elemIndex, sortBy)
import Data.Maybe (fromJust)
import Data.Ord (comparing)

distanceTravelled :: [Char] -> [Char] -> Int
distanceTravelled _ [] = 0
distanceTravelled waypoints (instruction:instructions) =
    let idx = waypoints & drop 1 & elemIndex instruction & fromJust & (+) 1
    in idx + distanceTravelled (drop idx waypoints) instructions

colorRank :: Char -> Int
colorRank c = case c of
  'r' -> 0
  'v' -> 1
  'b' -> 2
  'g' -> 3
  'y' -> 4
  'o' -> 5

rearrange :: [Char] -> [Char]
rearrange = sortBy (comparing colorRank)

main :: IO ()
main = do
  program <- filter (/= '\n') <$> getContents
  let waypoints = cycle "roygbv"
  print (distanceTravelled waypoints program)
  print (distanceTravelled waypoints (rearrange program))
