import Aoc (solve)

data Direction = U | D | L | R

-- Compute the required time to print a `trace` at position `x` and `y`.
time :: Char -> Int -> Int -> Int
time trace x y = base * multiplier
  where
    base = case trace of
      '|' -> 2
      '-' -> 3
      'F' -> 5
      '7' -> 7
      'L' -> 11
      'J' -> 13
      _ -> 0
    multiplier = 1 + y + 1000 * x

-- Determine if a character can make a connection in a direction.
connects :: Char -> Direction -> Bool
connects '.' _ = True
connects '|' U = True
connects '|' D = True
connects '-' L = True
connects '-' R = True
connects 'J' U = True
connects 'J' L = True
connects '7' D = True
connects '7' L = True
connects 'L' U = True
connects 'L' R = True
connects 'F' D = True
connects 'F' R = True
connects _ _ = False

-- Strictly determine if a character can make a connection in a direction.
--
-- Strict in this interpretation means that the requested character _must_ be
-- a trace, so '.' returns false.
connects' :: Char -> Direction -> Bool
connects' '.' _ = False
connects' t d = connects t d

-- Replace the character in `x` and `y` of `rows` with `target`
replace :: [[Char]] -> Char -> Int -> Int -> [[Char]]
replace rows target x y =
  let preY = take y rows
      postY = drop (y + 1) rows
      preX = take x (rows !! y)
      postX = drop (x + 1) (rows !! y)
   in preY ++ [preX ++ [target] ++ postX] ++ postY

-- Attempt to fix a trace at position `x` and `y` within `rows`.
--
-- Returns the new state of the mainboard, regardless if the specific trace
-- could be repaired or not.
fix :: [[Char]] -> Int -> Int -> [[Char]]
fix rows x y
  | y < 0 || x < 0 = rows
  | y > maxY || x > maxX = rows
  | tile /= '.' = rows
  | otherwise =
      let canU = y /= 0 && connects tileU D
          canD = y /= maxY && connects tileD U
          canL = x /= 0 && connects tileL R
          canR = x /= maxX && connects tileR L
          needsU = canU && connects' tileU D
          needsD = canD && connects' tileD U
          needsL = canL && connects' tileL R
          needsR = canR && connects' tileR L
       in case (needsU, needsL, needsR, needsD) of
            (True, False, False, True) -> replace' '|'
            (False, True, True, False) -> replace' '-'
            (True, True, False, False) -> replace' 'J'
            (True, False, True, False) -> replace' 'L'
            (False, True, False, True) -> replace' '7'
            (False, False, True, True) -> replace' 'F'
            (_, _, _, _) -> case (canU, canL, canR, canD) of
              (True, False, False, True) -> replace' '|'
              (False, True, True, False) -> replace' '-'
              (True, True, False, False) -> replace' 'J'
              (True, False, True, False) -> replace' 'L'
              (False, True, False, True) -> replace' '7'
              (False, False, True, True) -> replace' 'F'
              (_, _, _, _) -> rows
  where
    maxY = length rows - 1
    maxX = length (rows !! y) - 1
    tile = (rows !! y) !! x
    tileU = (rows !! (y - 1)) !! x
    tileD = (rows !! (y + 1)) !! x
    tileL = (rows !! y) !! (x - 1)
    tileR = (rows !! y) !! (x + 1)
    neighbors = [(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]
    replace' target = foldr (\n acc -> fix acc (fst n) (snd n)) (replace rows target x y) neighbors

part1 :: String -> Int
part1 input =
  let rows = lines input
      mainboard =
        foldr
          ( \y acc ->
              foldr
                (\x acc -> fix acc x y)
                acc
                [0 .. (length (acc !! y)) - 1]
          )
          rows
          [0 .. length rows - 1]
      durations =
        map
          ( \y ->
              let row = mainboard !! y
               in map (\x -> time (row !! x) x y) [0 .. length row - 1]
          )
          [0 .. length mainboard - 1]
   in sum (map sum durations)

main = do
  contents <- getContents
  solve part1 contents
