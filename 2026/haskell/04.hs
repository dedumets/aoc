import Aoc (solve)
import Data.List

-- Checks if a barcode can be recreated by a specific instruction sequence.
match :: String -> String -> Bool
match [] _ = True
match ('?' : xs) (y : ys) = match xs (ys ++ [y])
match (x : xs) (y : ys)
  | x == y = match xs (ys ++ [y])
  | otherwise = False

-- Given a list of allowed instructions, a generated list of instructions, and
-- a target barcode, recursively continues expanding the list of instructions
-- until the target barcode can be generated as short as possible from the
-- allowed instruction set.
mutate :: [Char] -> [[Char]] -> [Char] -> [Char]
mutate set candidates barcode =
  let instructions = concat (map (\instruction -> permutations instruction) candidates)
      result = find (\instruction -> match barcode instruction) instructions
   in case result of
        Just i -> i
        Nothing ->
          let next = concat (map (\i -> (map (\c -> (i : c)) candidates)) set)
           in mutate set next barcode

-- Repairs a broken barcode by converting it into the smallest character
-- sequence that can accurately represent it, given infinite cycles.
repair :: String -> String
repair barcode
  | minLength == 0 = "r"
  | minLength == 1 = [(candidates !! 0)]
  | otherwise =
      if match barcode candidates
        then candidates
        else mutate candidates [candidates] barcode
  where
    candidates = filter (\c -> c /= '?') (nub barcode)
    minLength = length candidates

part1 :: String -> Int
part1 input =
  let barcodes = lines input
      instructions = map repair barcodes
      lengths = map length instructions
   in sum lengths

main = do
  contents <- getContents
  solve part1 contents
