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

main = do
  -- TODO: Abstract away file handling; separate example from input.
  handle <- openFile "infiles/2026-01.txt" ReadMode
  contents <- hGetContents handle
  let ids :: [Int] = map read (lines contents)
  let apps :: M.Map Int Int = foldr mapAppearances M.empty ids
  let top = take 3 (L.sortOn (\(_, n) -> -n) (M.toList apps))
  let result = product (map fst top)
  print result
  hClose handle
