import Aoc (solve)
import Data.Char (isPunctuation)
import Data.Function (on)
import Data.Map qualified as Map

-- Splits a string into a list of strings based on a delimiting character.
wordsBy :: Char -> String -> [String]
wordsBy c s = case dropWhile (== c) s of
  "" -> []
  s' -> w : wordsBy c s''
    where
      (w, s'') = break (== c) s'

-- Parses a single input row in the format `[node]-[node],[node]...`, returning
-- a map keyed by each node with its defined connections as a list of values.
link :: String -> Map.Map Int [Int]
link input =
  let (key, rest) = break isPunctuation input
      key' = read key
      values = map read . wordsBy ',' $ drop 1 rest
      keyToValues = Map.singleton key' values
      valuesToKey = foldr (\value acc -> Map.insert value [key'] acc) Map.empty values
   in Map.union keyToValues valuesToKey

-- Finds the middle of a square grid of orthagonally connected nodes.
middle :: Map.Map Int [Int] -> Int
middle links
  | length core == 1 = head $ Map.keys core
  | otherwise = middle next
  where
    edge = Map.filter ((<= 3) . length) links
    core = Map.difference links edge
    next = Map.map (\vs -> filter (\v -> not $ v `elem` Map.keys edge) vs) core

part1 :: String -> Int
part1 input =
  let rows = lines input
      links = foldr (\row acc -> Map.unionWith (++) acc $ link row) Map.empty rows
   in middle links

main = do
  contents <- getContents
  solve part1 contents
