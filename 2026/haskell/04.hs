import Aoc (solve)

-- Compares an instruction set to a barcode partition of equal or shorter
-- length. Returns an augmented instruction set with new colors filled in by
-- the partition if the set can match the entire barcode, or Nothing otherwise.
evalBarcodePartition :: String -> String -> Maybe String
evalBarcodePartition barcode instructions = evalBarcodePartition' barcode instructions []
  where
    evalBarcodePartition' [] [] processed = Just (reverse processed)
    evalBarcodePartition' [] rest processed = Just ((reverse processed) ++ rest)
    evalBarcodePartition' _ [] _ = error "Invalid partition!"
    evalBarcodePartition' (x : xs) (y : ys) processed
      | x == y = evalBarcodePartition' xs ys (y : processed)
      | x == '?' = evalBarcodePartition' xs ys (y : processed)
      | y == '?' = evalBarcodePartition' xs ys (x : processed)
      | otherwise = Nothing

-- Splits a string into a list of substrings of a specific length. The last
-- element in the resulting list may be shorter if the string does not divide
-- equally by the requested length.
partitionByLength :: String -> Int -> [String]
partitionByLength [] _ = []
partitionByLength str len = take len str : partitionByLength (drop len str) len

-- Repairs a broken barcode by converting it into the smallest character
-- sequence that can accurately represent it, given infinite cycles.
repair :: String -> String
repair barcode = repair' barcode "?"
  where
    repair' barcode instructions =
      let partitions = partitionByLength barcode $ length instructions
       in compose partitions instructions
      where
        compose [] instructions' = instructions'
        compose (x : xs) instructions' = case evalBarcodePartition x instructions' of
          Just instructions'' -> compose xs instructions''
          Nothing -> repair' barcode (instructions ++ "?")

part1 :: String -> Int
part1 input =
  let barcodes = lines input
      instructions = map repair barcodes
      lengths = map length instructions
   in sum lengths

part2 :: String -> Int
part2 input =
  let barcode = filter (/= '\n') input
      instructions = repair barcode
   in length instructions

main = do
  contents <- getContents
  solve part1 contents
  solve part2 contents
