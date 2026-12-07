import Aoc (solveString)
import Data.List qualified as L
import Data.Map qualified as M

data Coordinate = Coordinate {x :: Int, y :: Int} deriving (Eq, Show)

-- Read a comma-separated string of two integers into a Coordinate.
readCoordinate :: String -> Coordinate
readCoordinate def =
  let split = case (L.elemIndex ',' def) of
        Just i -> splitAt i def
        Nothing -> error "Invalid coordinate"
   in let a = fst split
          b = drop 1 (snd split)
          a' = if "+" `L.isPrefixOf` a then drop 1 a else a
          b' = if "+" `L.isPrefixOf` b then drop 1 b else b
          x = read a'
          y = read b'
       in Coordinate {x = x, y = y}

-- Read a string containing two comma-separated integers into a Coordinate
-- and resolve this coordinate against the position of another
relativeCoordinate :: [String] -> String -> String -> Coordinate
relativeCoordinate defs relative relation =
  let source = trace defs relative
      delta = readCoordinate relation
      x1 = x source + x delta
      y1 = y source + y delta
   in Coordinate {x = x1, y = y1}

-- Find the coordinate directly halfway between two other coordinates.
midpointCoordinate :: [String] -> String -> String -> Coordinate
midpointCoordinate defs a b =
  let a' = trace defs a
      b' = trace defs b
      dx = x b' - x a'
      dy = y b' - y a'
      xc = x a' + dx `div` 2
      yc = y a' + dy `div` 2
   in Coordinate {x = xc, y = yc}

-- Find a `target` elements coordinate within a raw list of
-- string definitions for all known element coordinates.
trace :: [String] -> String -> Coordinate
trace defs target
  | length config == 4 = readCoordinate (config !! 3)
  | length config == 5 = relativeCoordinate defs (config !! 4) (config !! 2)
  | length config == 6 = midpointCoordinate defs (config !! 3) (config !! 5)
  | otherwise = error "Invalid pattern!"
  where
    result = L.find (\row -> (target ++ " ") `L.isPrefixOf` row) defs
    pattern = case result of
      Just v -> v
      Nothing -> error ("Unmapped target " ++ target ++ "!")
    config = words pattern

part1 :: String -> String
part1 input =
  let rows = lines input
      coordinate = trace rows "SHOVEL"
   in show (x coordinate) ++ "," ++ show (y coordinate)

main = do
  contents <- getContents
  solveString part1 contents
