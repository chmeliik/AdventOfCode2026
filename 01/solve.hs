module Main (main) where

import Data.IntMap qualified as M
import Data.List (sortOn)

parseInput :: String -> [Int]
parseInput = map read . lines

count :: [Int] -> [(Int, Int)]
count = M.toList . M.fromListWith (+) . map (,1)

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  let counts = count input
  let productOf3 = product . take 3 . map fst
  -- part 1
  print $ productOf3 $ sortOn (negate . snd) counts
  -- part 2
  print $ productOf3 $ sortOn snd counts
