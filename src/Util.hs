module Util (ints, map_at) where

import Data.Char (isDigit)
import Data.List qualified as L

ints :: String -> [Int]
ints [] = []
ints ('-' : c : rest)
  | isDigit c = let (ds, rest') = span isDigit (c : rest) in negate (read ds) : ints rest'
ints s@(c : rest)
  | isDigit c = let (ds, rest') = span isDigit s in read ds : ints rest'
  | otherwise = ints rest

map_at :: (a -> Bool) -> (a -> a) -> [a] -> [a]
map_at predicate f list = do
  let new_fun a = if (predicate a) then (f a) else a
  L.map new_fun list
