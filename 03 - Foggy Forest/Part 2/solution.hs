import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Debug.Trace (trace)

type Matrix = Vector (Vector Char)

toMatrix :: [String] -> Matrix
toMatrix = Vector.fromList . map Vector.fromList

isSquare :: Matrix -> Int -> Int -> Int -> Int -> Bool
isSquare _ _ _ 0 0 = False
isSquare matrix row col rowOffset colOffset =
  let numRows = length matrix
      numCols = length (matrix Vector.! 0)
      result =
        row + rowOffset + colOffset < numRows &&
        col + colOffset < numCols &&
        col - rowOffset >= 0 &&
        (matrix Vector.! row Vector.! col) == '#' &&
        (matrix Vector.! (row + rowOffset) Vector.! (col + colOffset)) == '#' &&
        (matrix Vector.! (row + rowOffset + colOffset) Vector.! (col + colOffset - rowOffset)) == '#' &&
        (matrix Vector.! (row + colOffset) Vector.! (col - rowOffset)) == '#'
      msg =
        "TRUE: row=" ++ show row ++
        ", col=" ++ show col ++
        ", rowOffset=" ++ show rowOffset ++
        ", colOffset=" ++ show colOffset
  in if result
    then trace msg True
    else False

countSquaresAtCell :: Matrix -> Int -> Int -> Int
countSquaresAtCell matrix row col =
  let numRows = length matrix
      numCols = length (matrix Vector.! 0)
      maxRowOffset = numRows - row - 1
      maxColOffset = numCols - col - 1
  in length (filter (== True) [isSquare matrix row col rowOffset colOffset | rowOffset <- [0..maxRowOffset], colOffset <- [1..maxColOffset]])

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