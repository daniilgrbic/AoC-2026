import Data.Function ((&))
import Data.List.Split (splitOn)
import Data.Map (Map)
import Data.Set (Set)

import qualified Data.Map as Map
import qualified Data.Set as Set

type Edge = (Int, Int)
type Graph = Map Int (Set Int)

parseEntry :: String -> [Edge]
parseEntry entry =
  let [a, bs] = splitOn "-" entry
  in [(read a, read b) | b <- splitOn "," bs]

buildGraph :: [Edge] -> Graph
buildGraph edges =
  Map.fromListWith Set.union [entry | (a, b) <- edges, entry <- [(a, Set.singleton b), (b, Set.singleton a)]]

deleteNode :: Int -> Graph -> Graph
deleteNode a graph =
  graph
    & Map.map (Set.delete a)
    & Map.delete a

stripCornersAndLeaves :: Graph -> Graph
stripCornersAndLeaves graph =
  let corners = graph & Map.filter (\s -> length s == 1 || length s == 2) & Map.keys
  in foldl' (\acc f -> acc & f) graph [deleteNode i | i <- corners]

findCenter :: Graph -> Int
findCenter graph
  | length graph == 1 = (Map.keys graph) !! 0
  | otherwise = findCenter (stripCornersAndLeaves graph)

main :: IO()
main = do
  entries <- lines <$> getContents
  let edges = concatMap parseEntry entries
      graph = buildGraph edges
  print (findCenter graph)
