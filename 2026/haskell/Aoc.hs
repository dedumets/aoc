module Aoc (solveInt, solveString) where

import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Data.List (dropWhileEnd)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Text.Printf (printf)

formatDuration :: Word64 -> String
formatDuration ns
  | ns >= 1_000_000_000 = fmt (fromIntegral ns / 1e9) "s"
  | ns >= 1_000_000 = fmt (fromIntegral ns / 1e6) "ms"
  | ns >= 1_000 = fmt (fromIntegral ns / 1e3) "µs"
  | otherwise = show ns ++ " ns"
  where
    fmt x unit = trimZeros (printf "%.3g" (x :: Double)) ++ " " ++ unit

trimZeros :: String -> String
trimZeros s
  | '.' `elem` s = dropWhileEnd (== '.') (dropWhileEnd (== '0') s)
  | otherwise = s

solveInt :: (String -> Int) -> String -> IO ()
solveInt f input = do
  forced <- evaluate (force input)
  t0 <- getMonotonicTimeNSec
  r <- evaluate (force (f forced))
  t1 <- getMonotonicTimeNSec
  putStr $ formatDuration (t1 - t0) ++ "\t" ++ show r ++ "\t"

solveString :: (String -> String) -> String -> IO ()
solveString f input = do
  forced <- evaluate (force input)
  t0 <- getMonotonicTimeNSec
  r <- evaluate (force (f forced))
  t1 <- getMonotonicTimeNSec
  putStr $ formatDuration (t1 - t0) ++ "\t" ++ show r ++ "\t"
