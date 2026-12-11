import Aoc (solve)

eval :: Int -> [String] -> Int
eval acc [l, op, r, i, lc, opc, rc]
  | valid = eval acc [l, op, r]
  | otherwise = acc
  where
    comparator = if opc == ">" then GT else LT
    left = if lc == "acc" then acc else read lc
    right = if rc == "acc" then acc else read rc
    valid = compare left right == comparator
eval acc [l, op, r]
  | op == "+" = left + right
  | op == "-" = left - right
  | otherwise = error "Invalid operation!"
  where
    left = if l == "acc" then acc else read l
    right = if r == "acc" then acc else read r

part1 :: String -> Int
part1 input =
  let rows = lines input
      instructions = map (\row -> drop 2 (words row)) rows
   in foldl (\acc instruction -> eval acc instruction) 2026 instructions

main = do
  contents <- getContents
  solve part1 contents
