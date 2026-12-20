import Aoc (solve)
import Data.Char (isPunctuation)
import Data.List (unfoldr)
import Data.Map qualified as Map

-- Splits a string into a list of strings based on a delimiting character.
wordsBy :: Char -> String -> [String]
wordsBy c = unfoldr $ \s -> case dropWhile (== c) s of
  "" -> Nothing
  s' -> Just (break (== c) s')

-- Parses a single input row in the format `[node]-[node],[node]...`, returning
-- a map keyed by each node with its defined connections as a list of values.
link :: String -> Map.Map Int [Int]
link input =
  let (key, _ : rest) = break isPunctuation input
      key' = read key
      values = map read . wordsBy ',' $ rest
      keyToValues = Map.singleton key' values
      valuesToKey = Map.fromList [(v, [key']) | v <- values]
   in Map.union keyToValues valuesToKey

-- Finds the middle of a square grid of orthogonally connected nodes.
middle :: Map.Map Int [Int] -> Int
middle links
  | Map.size core == 1 = fst $ Map.findMin core
  | otherwise = middle next
  where
    edge = Map.filter ((<= 3) . length) links
    done = Map.keys edge
    core = Map.difference links edge
    next = Map.map (filter (`notElem` done)) core

part1 :: String -> Int
part1 input =
  let rows = lines input
      links = Map.unionsWith (++) (map link rows)
   in middle links

main = do
  contents <- getContents
  solve part1 contents
