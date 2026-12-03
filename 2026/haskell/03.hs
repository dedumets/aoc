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
square' :: [(Coordinate, Coordinate)] -> [(Coordinate, Coordinate, Coordinate, Coordinate)]
square' [] = []
square' (top : rest) =
  let topL = fst top
      topR = snd top
      delta = topL `diff` topR
      yd = fst delta
      xd = snd delta
      candidates = filter (\bot -> let botL = fst bot; botR = snd bot in topL /= botL && topR /= botR && botL `diff` botR == delta) rest
      matches = filter (\bot -> let botL = fst bot; botR = snd bot in fst botL - xd == fst topL && snd botL + yd == snd topL && fst botR - xd == fst topR && snd botR + yd == snd topR) candidates
   in map (\bot -> (fst top, snd top, fst bot, snd bot)) matches ++ square' rest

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
      squares = square' pairs
   in length squares

main = do
  contents <- getContents
  print ("Part 1: " ++ show (part1 contents))
  print ("Part 2: " ++ show (part2 contents))
