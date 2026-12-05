import qualified Data.Set as Set

import Data.Char (digitToInt)
import Control.Monad (replicateM)
import Data.Set (Set)

oct :: Int -> Int
oct 0 = 0
oct n = (oct (n `div` 8)) * 10 + (n `mod` 8)

replaceDigit :: Char -> Char -> (Int -> Int)
replaceDigit a b =
  let repl ch
        | ch == a = b
        | otherwise = ch
  in read . map repl . show

parseButton :: String -> (Int -> Int)
parseButton "bksp" = \x -> x `div` 10
parseButton "oct" = oct
parseButton ['/', digit] = \x -> x `div` (digitToInt digit)
parseButton ['*', digit] = (*) (digitToInt digit)
parseButton [a, '-', '>', b] = replaceDigit a b
parseButton [digit] = \x -> x * 10 + (digitToInt digit)

stripButton :: String -> String
stripButton = filter (\c -> c /= '[' && c /= ']')

possibleInThree :: [(Int -> Int)] -> Set Int
possibleInThree actions =
  let permutations = replicateM 3 actions
      combined = map (foldr (.) id) permutations
  in Set.fromList [f 0 | f <- combined]

allPossible' :: Set Int -> Set Int -> [(Int -> Int)] -> Set Int
allPossible' done next actions
  | Set.null next = done
  | otherwise =
      let reachable = Set.fromList . filter (< 10000) $ [f n | f <- actions, n <- Set.toList next]
          newDone = Set.union done next
          newNext = Set.difference reachable newDone
      in allPossible' newDone newNext actions

allPossible :: [(Int -> Int)] -> Set Int
allPossible = allPossible' Set.empty (Set.fromList [0])

main :: IO ()
main = do
  actions <- map (parseButton . stripButton) . words . filter (/= '\n') <$> getContents
  print (sum . possibleInThree $ actions)
  print (sum . allPossible $ actions)
