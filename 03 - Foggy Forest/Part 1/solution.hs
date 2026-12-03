import Data.Vector (Vector)
import qualified Data.Vector as Vector

type Matrix = Vector (Vector Char)

toMatrix :: [String] -> Matrix
toMatrix = Vector.fromList . map Vector.fromList

isSquare :: Matrix -> Int -> Int -> Int -> Bool
isSquare matrix row col size =
  (matrix Vector.! row Vector.! col) == '#' &&
  (matrix Vector.! (row + size - 1) Vector.! col) == '#' &&
  (matrix Vector.! row Vector.! (col + size - 1)) == '#' &&
  (matrix Vector.! (row + size - 1) Vector.! (col + size - 1)) == '#'

countSquaresAtCell :: Matrix -> Int -> Int -> Int
countSquaresAtCell matrix row col =
  let numRows = length matrix
      numCols = length (matrix Vector.! 0)
      maxSize = min (numRows - row) (numCols - col)
  in length (filter (== True) [isSquare matrix row col size | size <- [2..maxSize]])

solve :: Matrix -> Int
solve matrix =
  let numRows = length matrix
      numCols = length (matrix Vector.! 0)
  in sum [countSquaresAtCell matrix row col | row <- [0..(numRows - 2)], col <- [0..(numCols - 2)]]

main :: IO ()
main = do
  input <- getContents
  let matrix :: Matrix
      matrix = toMatrix (lines input)
  print (solve matrix)