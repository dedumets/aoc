import Data.Map qualified as M
import System.IO

step :: String -> Char -> Int
step [] _ = 0
step (x : xs) i
  | x == i = 1
  | otherwise = 1 + step xs i

count :: String -> String -> Int
count waypoints program = foldl (\acc c -> acc + step (drop (acc + 1) waypoints) c) 0 program

part1 :: String -> Int
part1 input =
  let instructions = "roygbv"
      waypoints = cycle instructions
   in count waypoints (init input)

part2 :: String -> Int
part2 input =
  let instructions = "roygbv"
      waypoints = cycle instructions
      priority = "r" ++ (reverse (drop 1 instructions))
      initialAppearances = M.fromList (map (\c -> (c, 0)) instructions)
      addAppearance = \c apps -> M.update (\n -> Just (n + 1)) c apps
      appearances = foldr addAppearance initialAppearances (init input)
      reorder =
        ( \acc c ->
            let count = (M.lookup c appearances)
             in case count of
                  Just n -> acc ++ replicate n c
                  Nothing -> acc
        )
      program = foldl reorder "" priority
   in count waypoints program

main = do
  -- TODO: Abstract away file handling; separate example from input.
  handle <- openFile "infiles/2026-02.txt" ReadMode
  contents <- hGetContents handle
  print ("Part 1: " ++ show (part1 contents))
  print ("Part 2: " ++ show (part2 contents))
  hClose handle
