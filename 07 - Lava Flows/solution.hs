import Control.Monad (forM_)
import Data.Function ((&))
import Data.List (nub)
import System.Environment (getArgs)
import System.FilePath (replaceExtension)
import System.Process (readProcess)

import qualified Data.Map as Map
import qualified Data.SBV as SBV

data Position
  = Exact Int Int
  | Between String String
  | From String Int Int
  deriving Show

type Rule = (String, Position)

parseRule :: [String] -> Rule
parseRule [self, "is", "at", x, y] = (self, Exact (read x) (read y))
parseRule [self, "is", dx, dy, "from", ref] = (self, From ref (read dx) (read dy))
parseRule [self, "is", "between", a, "and", b] = (self, Between a b)

references :: Rule -> [String]
references (self, Exact _ _) = [self]
references (self, Between a b) = [self, a, b]
references (self, From r _ _) = [self, r]

split :: String -> [String]
split = words . map (\c -> if c == ',' then ' ' else c)

smt2app :: String -> [String] -> String
smt2app op args = "(" ++ unwords (op : args) ++ ")"

smt2declare :: String -> String
smt2declare name = smt2app "declare-const" [name, "Real"]

smt2rule :: Rule -> [String]
smt2rule (point, position) = case position of
    Exact x y -> [
        smt2assert (smt2eq px (smt2lit x)),
        smt2assert (smt2eq py (smt2lit y))
      ]
    Between a b ->
      let ax = "x_" ++ a
          ay = "y_" ++ a
          bx = "x_" ++ b
          by = "y_" ++ b
      in [
          smt2assert (smt2eq px (smt2div (smt2sum ax bx) "2.0")),
          smt2assert (smt2eq py (smt2div (smt2sum ay by) "2.0"))
        ]
    From q dx dy ->
      let qx = "x_" ++ q
          qy = "y_" ++ q
      in [
          smt2assert (smt2eq px (smt2sum qx (smt2lit dx))),
          smt2assert (smt2eq py (smt2sum qy (smt2lit dy)))
        ]
  where
    px = "x_" ++ point
    py = "y_" ++ point
    smt2assert expr = smt2app "assert" [expr]
    smt2lit num
      | num < 0 = smt2app "-" [show (abs num) ++ ".0"]
      | otherwise = show num ++ ".0"
    smt2binaryOp op a b = smt2app op [a, b]
    smt2eq = smt2binaryOp "="
    smt2div = smt2binaryOp "/"
    smt2sum = smt2binaryOp "+"

main :: IO ()
main = do
  [path] <- getArgs
  input <- readFile path

  let entries =
        input
          & filter (/= '+')
          & lines
          & map split
          & map parseRule
      points = nub (concatMap references entries)
      vars = concat [["x_" ++ p, "y_" ++ p] | p <- points]

      queried = filter (`elem` points) ["SHOVEL", "X"]
      smt2 = map smt2declare vars
          ++ concatMap smt2rule entries
          ++ ["(check-sat)"]
          ++ [smt2app "get-value" ["(" ++ unwords ["x_" ++ p ++ " y_" ++ p | p <- queried] ++ ")"]]

  writeFile (replaceExtension path "smt2") (unlines smt2)
  putStr =<< readProcess "z3" ["-in"] (unlines smt2)
