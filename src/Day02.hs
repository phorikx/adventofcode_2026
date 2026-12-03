module Day02 (solve) where

import Data.List (elemIndex, length, sortOn)
import Data.Maybe (fromMaybe)

solve :: String -> IO ()
solve input = do
  let xs = head (lines input)
  print (part1 xs)
  print (part2 xs)

part1 :: [Char] -> Int
part1 string = part_1_helper 0 'r' string

part_1_helper :: Int -> Char -> [Char] -> Int
part_1_helper int _char [] = int
part_1_helper int char (x : xs) = do
  let string = "roygbv"
  let current_pos = fromMaybe 0 (elemIndex char string)
  let next_pos = fromMaybe 0 (elemIndex x string)
  if next_pos > current_pos
    then part_1_helper (int + next_pos - current_pos) x xs
    else part_1_helper (int + (length string) + next_pos - current_pos) x xs

part2 :: [Char] -> Int
part2 string = part_1_helper 0 'r' (sortOn sorter string)

sorter :: Char -> Int
sorter char
  | char == 'r' = 1
  | char == 'v' = 2
  | char == 'b' = 3
  | char == 'g' = 4
  | char == 'y' = 5
  | char == 'o' = 6
  | True = 7
