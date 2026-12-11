parseCond :: [String] -> (Int -> Bool)
parseCond [] = \x -> True
parseCond ["if", "acc", "<", num] = \acc -> acc < (read num)
parseCond ["if", "acc", ">", num] = \acc -> acc > (read num)

parseInstr :: [String] -> ((Int -> Int), (Int -> Bool))
parseInstr ("acc":"=":"acc":"+":num:cond) = (\acc -> acc + (read num), parseCond cond)
parseInstr ("acc":"=":num:"-":"acc":cond) = (\acc -> (read num) - acc, parseCond cond)

applyInstruction :: Int -> String -> Int
applyInstruction num instr =
  let (f, cond) = parseInstr (words instr)
  in if cond num then f num else num

main :: IO ()
main = do
  input <- getContents
  let instructions = lines input
  print (foldl applyInstruction 2026 instructions)
