module Main (main) where

import Day01 qualified
import System.Environment (getArgs)

solutions :: [(Int, String -> IO ())]
solutions = [(1, Day01.solve)]

main :: IO ()
main = do
  [day] <- map read <$> getArgs
  input <- getContents
  case lookup day solutions of
    Just solve -> solve input
    Nothing -> putStrLn ("no sulution for day " <> show day)
