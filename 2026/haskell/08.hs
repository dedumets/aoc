import Aoc (solve)
import Data.Char (isPunctuation)

-- Extends the seed until it reaches a minimum length.
extend :: [Char] -> Int -> Int -> [Char]
extend seed minLength depth
  | length seed >= minLength = seed
  | otherwise =
      let source = take depth $ drop (depth - 1) seed
       in extend (seed ++ reverse source) minLength (depth + 1)

part1 :: String -> String
part1 input =
  let rows = lines input
      (seed : start' : length' : _) = map (drop 2 . dropWhile (not . isPunctuation)) rows
      start = read start'
      length = read length'
      extended = extend seed (start + length) 1
   in take length $ drop (start - 1) extended

main = do
  contents <- getContents
  solve part1 contents
