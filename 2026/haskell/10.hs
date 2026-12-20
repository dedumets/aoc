import Aoc (solve)
import Data.List

type Coordinate = (Int, Int)

type Maze = [[Char]]

data Direction = U | D | L | R

directions = [U, D, L, R]

instance Show Direction where
  show U = "U"
  show D = "D"
  show L = "L"
  show R = "R"

-- Parse the lines of the input into a list of regions.
parseRegions :: [[Char]] -> [Maze]
parseRegions [] = []
parseRegions rows =
  let (maze, rest) = break null rows
   in maze : parseRegions (drop 1 rest)

-- Finds the (y,x) coordinates of all robots in a single region.
findRobots :: Maze -> [Coordinate]
findRobots [] = []
findRobots region =
  let indexedRows = zip [0 ..] region
   in concatMap (\(y, row) -> zip (repeat y) (elemIndices '@' row)) indexedRows

-- Perform a single step in an orthogonal direction from a coordinate.
step :: Coordinate -> Direction -> Coordinate
step (y, x) U = (y - 1, x)
step (y, x) D = (y + 1, x)
step (y, x) L = (y, x - 1)
step (y, x) R = (y, x + 1)

-- Extract the floor tile from the maze at a given coordinate.
tile :: Maze -> Coordinate -> Char
tile maze (y, x) = maze !! y !! x

-- Perform breadth-first search to find the shortest move set to the shelter
-- in a maze. To facilitate a recursive algorithm, the queue consists of tuples
-- where the first value is the coordinate to visit, and the second value is
-- a list of moves taken to reach that coordinate.
bfs :: Maze -> [Coordinate] -> [(Coordinate, [Direction])] -> [Direction]
bfs _ _ [] = []
bfs maze _ ((node, path) : _)
  | tile maze node == 'S' = path
bfs maze visited ((node, path) : queue) =
  let adjacent = map (\dir -> (step node dir, path ++ [dir])) directions
      new = filter ((`notElem` visited) . fst) adjacent
      next = filter ((/= '#') . tile maze . fst) new
   in bfs maze (visited ++ map fst next) (queue ++ next)

part1 :: String -> Int
part1 input =
  let rows = lines input
      regions = parseRegions rows
      robots = map findRobots regions
      paths =
        map
          ( \(region, robots') ->
              map
                (\robot -> bfs region [robot] [(robot, [])])
                robots'
          )
          $ zip regions robots
      lengths = map (map length) paths
      sums = map sum lengths
   in product sums

main = do
  contents <- getContents
  solve part1 contents
