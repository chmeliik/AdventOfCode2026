module Main (main) where

import Data.List (sortOn)

parseInput :: String -> [Int]
parseInput = map colorToIndex . takeWhile (/= '\n')
  where
    colorToIndex 'r' = 0
    colorToIndex 'o' = 1
    colorToIndex 'y' = 2
    colorToIndex 'g' = 3
    colorToIndex 'b' = 4
    colorToIndex 'v' = 5

waypointDistance :: Int -> Int -> Int
waypointDistance a b =
  case b - a of
    0 -> 6 -- robot is at X, next instruction is X => robot has to do a full lap
    n -> n `mod` 6

totalDistance :: [Int] -> Int
totalDistance waypoints = sum $ zipWith waypointDistance (0 : waypoints) waypoints

bestPossibleDistance :: [Int] -> Int
bestPossibleDistance =
  -- For optimal distance, same-color waypoints will always be grouped together.
  -- All that matters is how we arrange the colors we actually have.
  -- If we had all the colors, the optimal arrangement would be rvbgyo,
  -- i.e. sorted in reverse order by their distance from 0.
  -- Even if some colors are missing, the remaining ones will still be in that order.
  totalDistance . sortOn (negate . waypointDistance 0)

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ totalDistance input
  -- part 2
  print $ bestPossibleDistance input
