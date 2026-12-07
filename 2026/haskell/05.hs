import Aoc (solveInt)
import Data.Char (digitToInt)
import Data.List qualified as L
import Data.Map qualified as M
import Numeric (readDec, showOct)

operate :: Int -> Char -> String -> Int
operate v op number
  | op == '*' = v * n
  | op == '/' = v `div` n
  | otherwise = error "Invalid operation!"
  where
    n = read number

replace :: Int -> Char -> Char -> Int
replace source from to
  | from == to = source
  | otherwise = target
  where
    s = show source
    target = read (foldr (\c acc -> if c == from then to : acc else c : acc) "" s)

press' :: Int -> String -> Int
press' v "oct" =
  let octal = showOct v ""
      decimal = readDec octal
   in case decimal of
        (x : _) -> fst x
        otherwise -> 0
press' v "bksp" = v `div` 10
press' v (digit : []) =
  let n = digitToInt digit
   in if v == 0 then n else v * 10 + n
press' v (head : rest)
  | length rest == 1 = operate v head rest
  | otherwise = replace v head (rest !! 2)

press :: Int -> String -> Int
press v (x : xs)
  | x == '[' = press' v (fst (splitAt (length xs - 1) xs))
  | otherwise = error "Invalid button!"

combineWithDepth :: Int -> [String] -> M.Map (Int, String) Int -> Int -> Int -> M.Map (Int, String) Int
combineWithDepth n buttons cache depth maxDepth
  | depth > maxDepth = cache
  | otherwise =
      let actions = zip (repeat n) buttons
          undiscovered = filter (\action -> action `M.notMember` cache) actions
       in case undiscovered of
            [] -> cache
            rest ->
              M.unions
                ( map
                    ( \action ->
                        let result = n `press` snd action
                            newCache = M.insert action result cache
                         in combineWithDepth result buttons newCache (depth + 1) maxDepth
                    )
                    undiscovered
                )

combineWithLength :: Int -> [String] -> M.Map (Int, String) Int -> Int -> M.Map (Int, String) Int
combineWithLength n buttons cache maxLength
  | length (show n) > maxLength = cache
  | otherwise =
      let actions = zip (repeat n) buttons
          undiscovered = filter (\action -> action `M.notMember` cache) actions
       in case undiscovered of
            [] -> cache
            rest ->
              foldr
                ( \action acc ->
                    let result = n `press` snd action
                        newCache = M.insert action result acc
                     in combineWithLength result buttons newCache maxLength
                )
                cache
                undiscovered

part1 :: String -> Int
part1 input =
  let buttons = words input
      combinations = combineWithDepth 0 buttons M.empty 1 3
      results = M.elems combinations
   in sum (L.nub results)

part2 :: String -> Int
part2 input =
  let buttons = words input
      combinations = combineWithLength 0 buttons M.empty 4
      results = M.elems combinations
   in sum (filter (\result -> result < 10000) (L.nub results))

main = do
  contents <- getContents
  solveInt part1 contents
  solveInt part2 contents
