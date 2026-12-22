import Aoc (solve)
import Data.Set qualified as Set

type Range = (Int, Int)

-- Merges two ranges into one if possible.
mergeRange :: Range -> Range -> Maybe Range
mergeRange x y =
  let loX = min (fst x) (snd x)
      hiX = max (fst x) (snd x)
      loY = min (fst y) (snd y)
      hiY = max (fst y) (snd y)
      bot = min hiX hiY
      top = max loX loY
   in if bot >= top || abs (top - bot) == 1
        then
          Just (min loX loY, max hiX hiY)
        else
          Nothing

-- Merges all overlapping ranges within a list of ranges, returning the new list.
mergeRanges :: Set.Set Range -> Set.Set Range
mergeRanges ranges = Set.fromAscList $ mergeRanges' (Set.toAscList ranges)
  where
    mergeRanges' :: [Range] -> [Range]
    mergeRanges' [] = []
    mergeRanges' (a : []) = [a]
    mergeRanges' (a : b : rest) = case mergeRange a b of
      Just merged -> mergeRanges' (merged : rest)
      Nothing -> a : mergeRanges' (b : rest)

-- Evaluates an addition or subtraction operation between two numbers.
evalOperation :: Int -> String -> Int -> Int
evalOperation left operator right
  | operator == "+" = left + right
  | operator == "-" = left - right
  | otherwise = error "Invalid operation!"

-- Evaluates a comparison between acc and another number.
evalComparison :: Int -> String -> Int -> Bool
evalComparison acc opeartor other
  | opeartor == "<" = compare acc other == LT
  | opeartor == ">" = compare acc other == GT
  | otherwise = error "Invalid comparison!"

-- Given a target accumulator value and an unconditional instruction, compute
-- the source accumulator value that can produce the target accumulator.
evalReverse :: Int -> [String] -> Int
evalReverse acc [l, op, r] = evalOperation left op right
  where
    invert = r == "acc" && op == "-"
    read' v =
      if v == "acc"
        then acc
        else
          if invert
            then (read v)
            else -(read v)
    left = read' l
    right = read' r

-- Given a current accumulator value and an instruction, compute the
-- new accumulator value after performing the instruction.
eval :: Int -> [String] -> Int
eval acc [l, op, r, _, lc, opc, rc]
  | evalComparison acc opc (read rc) = eval acc [l, op, r]
  | otherwise = acc
eval acc [l, op, r] = evalOperation left op right
  where
    left = if l == "acc" then acc else read l
    right = if r == "acc" then acc else read r

part1 :: String -> Int
part1 input =
  let instructions = map (drop 2 . words) $ lines input
   in foldl' eval 2026 instructions

part2 :: String -> Int
part2 input =
  let instructions = reverse $ map (drop 2 . words) $ lines input
      step acc instruction = mergeRanges $ foldMap expand acc
        where
          expand (lo, hi) =
            let lo' = evalReverse lo $ take 3 instruction
                hi' = evalReverse hi $ take 3 instruction
                condition = drop 5 instruction
             in Set.fromList $ trimEval (min lo' hi', max lo' hi') condition ++ trimCond (lo, hi) condition
            where
              trimEval :: Range -> [String] -> [Range]
              trimEval x [] = [x]
              trimEval (lo'', hi'') ("<" : y : []) = let hi''' = min hi'' $ read y - 1 in if hi''' >= lo'' then [(lo'', hi''')] else []
              trimEval (lo'', hi'') (">" : y : []) = let lo''' = max lo'' $ read y + 1 in if hi'' >= lo''' then [(lo''', hi'')] else []
              trimCond :: Range -> [String] -> [Range]
              trimCond x [] = []
              trimCond (lo'', hi'') ("<" : y : []) = let lo''' = max lo'' $ read y in if hi'' >= lo''' then [(lo''', hi'')] else []
              trimCond (lo'', hi'') (">" : y : []) = let hi''' = min hi'' $ read y in if hi''' >= lo'' then [(lo'', hi''')] else []
      starters = foldl' step (Set.singleton (2026, 2026)) instructions
   in Set.foldl' (\acc range -> acc + size range) 0 starters
  where
    size (lo, hi) = (hi - lo) + 1

main = do
  contents <- getContents
  solve part1 contents
  solve part2 contents
