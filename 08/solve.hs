module Main (main) where

import Data.List (scanl')

parseInput :: String -> (String, Int, Int)
parseInput text = (seed, read start, read len)
  where
    [seedLine, startLine, lengthLine] = lines text
    [_, seed] = words seedLine
    [_, _, start] = words startLine
    [_, _, len] = words lengthLine

step :: Int -> String -> String
step n seed = seed ++ reverse (take n $ drop (n - 1) seed)

findPassword :: String -> Int -> Int -> String
findPassword seed start len =
  head $
    filter ((== len) . length) $
      map takePass infinitePasswords
  where
    infinitePasswords = scanl' (flip step) seed [1 ..]
    takePass = take len . drop (start - 1)

main :: IO ()
main = do
  (seed, start, len) <- parseInput <$> readFile "input.txt"
  -- part 1
  putStrLn $ findPassword seed start len
