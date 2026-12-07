import Aoc (solveString)
import Data.List qualified as L
import Data.Map qualified as M

data Coordinate = Coordinate {x :: Int, y :: Int} deriving (Eq, Show)

-- Read a comma-separated `def` of two integers into a Coordinate.
readCoordinate :: String -> Coordinate
readCoordinate def =
  let split = case (L.elemIndex ',' def) of
        Just i -> splitAt i def
        Nothing -> error "Invalid coordinate!"
   in let a = fst split
          b = drop 1 (snd split)
          a' = if "+" `L.isPrefixOf` a then drop 1 a else a
          b' = if "+" `L.isPrefixOf` b then drop 1 b else b
          x = read a'
          y = read b'
       in Coordinate {x = x, y = y}

-- Compute an elements' coordinate `relative` to another `relation` element
-- from a raw list of `defs` of all known element coordinates.
relativeCoordinate :: [String] -> String -> String -> Maybe Coordinate
relativeCoordinate defs relative relation =
  case trace defs relative of
    Just source ->
      let delta = readCoordinate relation
          x1 = x source + x delta
          y1 = y source + y delta
       in Just Coordinate {x = x1, y = y1}
    Nothing -> Nothing

-- Find the coordinate directly halfway between coordinates `a` and `b` from
-- a raw list of `defs` of all known element coordinates.
midpointCoordinate :: [String] -> String -> String -> Maybe Coordinate
midpointCoordinate defs a b =
  case trace defs a of
    Just a' ->
      case trace defs b of
        Just b' ->
          let dx = x b' - x a'
              dy = y b' - y a'
              xc = x a' + dx `div` 2
              yc = y a' + dy `div` 2
           in Just Coordinate {x = xc, y = yc}
        Nothing -> Nothing
    Nothing -> Nothing

-- Find the coordinate of `target` within a raw list of
-- `defs` of all known element coordinates.
trace :: [String] -> String -> Maybe Coordinate
trace defs target =
  let result = L.find (\row -> (target ++ " ") `L.isPrefixOf` row) defs
   in case result of
        Just pattern ->
          let config = words pattern
           in case length config of
                4 -> Just (readCoordinate (config !! 3))
                5 -> relativeCoordinate defs (config !! 4) (config !! 2)
                6 -> midpointCoordinate defs (config !! 3) (config !! 5)
                otherwise -> Nothing
        Nothing -> Nothing

part1 :: String -> String
part1 input =
  let rows = lines input
      coordinate = trace rows "SHOVEL"
   in case coordinate of
        Just c -> show (x c) ++ "," ++ show (y c)
        Nothing -> "SHOVEL not found!"

main = do
  contents <- getContents
  solveString part1 contents
