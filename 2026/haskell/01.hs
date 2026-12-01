import Data.List qualified as L
import Data.Map qualified as M
import System.IO

mapAppearances :: Int -> M.Map Int Int -> M.Map Int Int
mapAppearances n m
  | M.null m = M.fromList [(n, 1)]
  | otherwise = M.alter count n m
  where
    count :: Maybe Int -> Maybe Int
    count v = case v of
      Just value -> Just (value + 1)
      Nothing -> Just 1

part1 :: String -> Int
part1 input =
  let ids :: [Int] = map read (lines input)
      apps :: M.Map Int Int = foldr mapAppearances M.empty ids
      top = take 3 (L.sortOn (\(_, n) -> -n) (M.toList apps))
   in product (map fst top)

part2 :: String -> Int
part2 input =
  let ids :: [Int] = map read (lines input)
      apps :: M.Map Int Int = foldr mapAppearances M.empty ids
      bot = take 3 (L.sortOn snd (M.toList apps))
   in product (map fst bot)

main = do
  -- TODO: Abstract away file handling; separate example from input.
  handle <- openFile "infiles/2026-01.txt" ReadMode
  contents <- hGetContents handle
  print ("Part 1: " ++ show (part1 contents))
  print ("Part 2: " ++ show (part2 contents))
  hClose handle
