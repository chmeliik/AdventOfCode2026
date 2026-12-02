module Main (main) where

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

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ sum $ zipWith waypointDistance (0 : input) input
