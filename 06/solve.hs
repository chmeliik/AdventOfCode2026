module Main (main) where

import Data.Char (isDigit)
import Data.IntMap qualified as M
import Data.List (foldl')
import Data.List.NonEmpty qualified as L

type GridConnections = [(Int, Int)]

parseInput :: String -> GridConnections
parseInput = concatMap parseLine . lines
  where
    parseLine line = do
      let parts = groupWith isDigit line
      let (x : xs) = map read $ filter (any isDigit) parts
      map (x,) xs

    groupWith f = map L.toList . L.groupWith f

countConnections :: GridConnections -> M.IntMap Int
countConnections = foldl' (flip f) M.empty
  where
    f (x, y) = M.insertWith (+) x 1 . M.insertWith (+) y 1

findCenter :: GridConnections -> Int
findCenter graph = do
  let counts = countConnections graph
  -- points in the "inner square" all connect to 4 other points,
  -- points on the perimeter only connect to 2 or 3
  let innerSquare = M.filter (== 4) counts
  if M.size innerSquare == 1
    then head (M.keys innerSquare)
    else
      -- drop the perimeter and repeat the process
      findCenter
        [ (x, y)
          | (x, y) <- graph,
            M.member x innerSquare && M.member y innerSquare
        ]

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ findCenter input
