import Data.List (sort)
import Data.Maybe (catMaybes)

type Mapping = (Int -> Int)
type Range = (Int, Int)

data Condition
  = Unconditional
  | LessThan Int
  | GreaterThan Int
  | LessThanOrEqual Int
  | GreaterThanOrEqual Int

parseCondition :: [String] -> Condition
parseCondition [] = Unconditional
parseCondition ["if", "acc", "<", num] = LessThan (read num)
parseCondition ["if", "acc", ">", num] = GreaterThan (read num)

parseInstruction :: [String] -> (Mapping, Condition)
parseInstruction ("acc":"=":"acc":"+":num:cond) = (\acc -> acc + (read num), parseCondition cond)
parseInstruction ("acc":"=":num:"-":"acc":cond) = (\acc -> (read num) - acc, parseCondition cond)

parseInverseInstruction :: [String] -> (Mapping, Condition)
parseInverseInstruction ("acc":"=":"acc":"+":num:cond) = (\acc -> acc - (read num), parseCondition cond)
parseInverseInstruction ("acc":"=":num:"-":"acc":cond) = (\acc -> (read num) - acc, parseCondition cond)

clipRange :: Condition -> Range -> Maybe Range
clipRange (GreaterThan n) (a, b)
  | n >= b - 1 = Nothing
  | n >= a - 1 = Just (n + 1, b)
  | otherwise  = Just (a, b)
clipRange (GreaterThanOrEqual n) (a, b)
  | n >= b     = Nothing
  | n >= a     = Just (n, b)
  | otherwise  = Just (a, b)
clipRange (LessThan n) (a, b)
  | n <= a     = Nothing
  | n <= b     = Just (a, n)
  | otherwise  = Just (a, b)
clipRange (LessThanOrEqual n) (a, b)
  | n < a      = Nothing
  | n < b      = Just (a, n + 1)
  | otherwise  = Just (a, b)

-- Applies an affine mapping to a non-empty half-open range [a, b).
-- Examples:
--   mapRange (\acc -> 100 - acc) (50, 51) --> (50, 51)
--   mapRange (\acc -> 100 + acc) (50, 51) --> (150, 151)
mapRange :: Mapping -> Range -> Range
mapRange f (a, b) = (min (f a) (f (b - 1)), (max (f a) (f (b - 1))) + 1)

-- Merges a range into a sorted list of ranges. Example:
--   mergeRangeIntoList (0, 6) [(1, 2), (5, 10), (11, 14)] --> [(0, 10), (11, 14)]
mergeRangeIntoList :: Range -> [Range] -> [Range]
mergeRangeIntoList new [] = [new]
mergeRangeIntoList (new_a, new_b) ((old_a, old_b) : other)
  | new_b >= old_a = mergeRangeIntoList (new_a, max old_b new_b) other
  | otherwise = (new_a, new_b) : (old_a, old_b) : other

mergeRanges :: [Range] -> [Range]
mergeRanges [] = []
mergeRanges (r:rs) = mergeRangeIntoList r (mergeRanges rs)

applyToInteger :: (Mapping, Condition) -> Int -> Int
applyToInteger (f, Unconditional) x = f x
applyToInteger (f, GreaterThan n) x = if x > n then f x else x
applyToInteger (f, LessThan n) x = if x < n then f x else x

-- Given an inverse mapping and condition, returns all input ranges that map into the given target range.
-- Examples:
--   applyToRange (\x -> x - 50, LessThan 75) (100, 150) --> [(50, 75), (100, 150)]
--   applyToRange (\x -> x - 50, GreaterThan 75) (100, 150) --> [(76, 100)]
applyInverseToRange :: (Mapping, Condition) -> Range -> [Range]
applyInverseToRange (inv, Unconditional) range =
  [mapRange inv range]
applyInverseToRange (inv, LessThan n) range =
  mergeRanges . sort . catMaybes $ [clipRange (LessThan n) (mapRange inv range), clipRange (GreaterThanOrEqual n) range]
applyInverseToRange (inv, GreaterThan n) range =
  mergeRanges . sort . catMaybes $ [clipRange (GreaterThan n) (mapRange inv range), clipRange (LessThanOrEqual n) range]

applyInverseToRanges :: (Mapping, Condition) -> [Range] -> [Range]
applyInverseToRanges (f, cond) ranges =
  let new = concatMap (applyInverseToRange (f, cond)) ranges
      sorted = sort new
      merged = mergeRanges sorted
  in merged

main :: IO ()
main = do
  input <- getContents
  let instructions = (map words . lines) input

  -- Part 1
  let partOneInstructions = map parseInstruction instructions
  print (foldl (\acc instr -> applyToInteger instr acc) 2026 partOneInstructions)
  
  -- Part 2
  let partTwoInstructions = (map parseInverseInstruction . reverse) instructions
  let finalRanges = foldl (\range instr -> applyInverseToRanges instr range) [(2026, 2027)] partTwoInstructions
  print (foldl (\acc (a, b) -> acc + (b - a)) 0 finalRanges)
