import Aoc (solveInt)
import Data.List qualified as L
import Data.Maybe (mapMaybe)
import System.IO

type Coordinate = (Int, Int)

locate :: [String] -> Char -> [[Coordinate]]
locate [] _ = []
locate space pin = map (\y -> zip (repeat y) (L.elemIndices pin (space !! y))) [0 .. length space - 1]

-- TODO: Merge with `pairRow` (needs refactor of part 1)
pair :: [Int] -> [(Int, Int)]
pair [] = []
pair (_ : []) = []
pair (x1 : xs) = map (\x2 -> (x1, x2)) xs ++ pair xs

-- TODO: Merge with `pair` (needs refactor of part 1)
pairRow :: [Coordinate] -> [(Coordinate, Coordinate)]
pairRow [] = []
pairRow (_ : []) = []
pairRow (first : rest) = map (\second -> (first, second)) rest ++ pairRow rest

pairDiagonal :: Coordinate -> [[Coordinate]] -> [(Coordinate, Coordinate)]
pairDiagonal _ [] = []
pairDiagonal first (row : rest) = map (\second -> (first, second)) (filter (\second -> snd second > snd first) row) ++ pairDiagonal first rest

pair' :: [[Coordinate]] -> [(Coordinate, Coordinate)]
pair' [] = []
pair' (row : rest) =
  let straight = pairRow row
      diagonal = concat (map (\first -> pairDiagonal first rest) row)
   in straight ++ diagonal ++ pair' rest

diff :: Coordinate -> Coordinate -> Coordinate
diff a b = (fst b - fst a, snd b - snd a)

invert :: Coordinate -> Coordinate
invert p = (snd p, fst p)

square :: [[(Int, Int)]] -> [(Int, Int, Int, Int)]
square [] = []
square (row : rest) =
  let candidates = filter (\pair -> snd pair - fst pair <= length rest) row
      matches = mapMaybe (\pair -> let bottom = rest !! (snd pair - fst pair - 1) in L.find (\altPair -> pair == altPair) bottom) candidates
   in map (\pair -> let delta = snd pair - fst pair in (fst pair, 0, snd pair, delta)) matches ++ square rest

-- TODO: Merge with `square` (needs refactor of part 1)
square' :: [(Coordinate, Coordinate)] -> [[Coordinate]] -> [(Coordinate, Coordinate, Coordinate, Coordinate)]
square' [] _ = []
square' (top : rest) trees =
  let topL = fst top
      topR = snd top
      delta = topL `diff` topR
      yd = fst delta
      xd = snd delta
      botLY = fst topL + xd
      botLX = snd topL - yd
      botL = (botLY, botLX)
      botRY = fst topR + xd
      botRX = snd topR - yd
      botR = (botRY, botRX)
      botLValid = length trees - 1 >= botLY && botL `elem` (trees !! botLY)
      botRValid = length trees - 1 >= botRY && botR `elem` (trees !! botRY)
   in if botLValid && botRValid then (topL, topR, botL, botR) : square' rest trees else square' rest trees

part1 :: String -> Int
part1 input =
  let rows = lines input
      trees = map (\row -> L.elemIndices '#' row) rows
      pairs = map (\row -> pair row) trees
      squares = square pairs
   in length squares

part2 :: String -> Int
part2 input =
  let rows = lines input
      trees = rows `locate` '#'
      pairs = pair' trees
      squares = square' pairs trees
   in length squares

main = do
  contents <- getContents
  solveInt part1 contents
  solveInt part2 contents
