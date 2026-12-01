module Day01 (solve) where

import Data.List qualified as L
import Util (ints, map_at)

solve :: String -> IO ()
solve input = do
  let xs = concatMap ints (lines input)
  print (part1 xs)
  print (part2 xs)

part1 :: [Int] -> Int
part1 input = do
  let pair_list = foldl' make_map [] input
  let ordered = L.sortOn snd pair_list
  let remaining_pairs = L.drop ((L.length ordered) - 3) ordered
  let vals = L.map fst remaining_pairs
  foldl' (*) 1 vals

make_map :: [(Int, Int)] -> Int -> [(Int, Int)]
make_map list int = do
  let indices = L.map fst list
  if elem int indices
    then map_at (\x -> fst x == int) (\(y) -> (int, (snd y) + 1)) list
    else (int, 1) : list

part2 :: [Int] -> Int
part2 input = do
  let pair_list = foldl' make_map [] input
  let ordered = L.sortOn snd pair_list
  let remaining_pairs = L.take 3 ordered
  let vals = L.map fst remaining_pairs
  foldl' (*) 1 vals
