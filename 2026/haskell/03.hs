import Data.List qualified as L
import Data.Maybe (mapMaybe)
import System.IO

pair :: [Int] -> [(Int, Int)]
pair [] = []
pair (_ : []) = []
pair (x1 : xs) = map (\x2 -> (x1, x2)) xs ++ pair xs

square :: [[(Int, Int)]] -> [(Int, Int, Int, Int)]
square [] = []
square (row : rest) =
  let candidates = filter (\pair -> snd pair - fst pair <= length rest) row
      matches = mapMaybe (\pair -> let bottom = rest !! (snd pair - fst pair - 1) in L.find (\altPair -> pair == altPair) bottom) candidates
   in map (\pair -> let delta = snd pair - fst pair in (fst pair, 0, snd pair, delta)) matches ++ square rest

part1 :: String -> Int
part1 input =
  let rows = lines input
      trees = map (\row -> L.elemIndices '#' row) rows
      pairs = map (\row -> pair row) trees
      squares = square pairs
   in length squares

part2 :: String -> Int
part2 input = 0

main = do
  contents <- getContents
  print ("Part 1: " ++ show (part1 contents))
