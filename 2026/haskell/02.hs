import System.IO

step :: String -> Char -> Int
step [] _ = 0
step (x : xs) i
  | x == i = 1
  | otherwise = 1 + step xs i

part1 :: String -> Int
part1 input =
  let waypoints = cycle "roygbv"
   in foldl (\acc c -> acc + step (drop (acc + 1) waypoints) c) 0 (init input)

main = do
  -- TODO: Abstract away file handling; separate example from input.
  handle <- openFile "infiles/2026-02.txt" ReadMode
  contents <- hGetContents handle
  print ("Part 1: " ++ show (part1 contents))
  hClose handle
