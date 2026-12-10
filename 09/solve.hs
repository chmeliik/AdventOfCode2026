module Main (main) where

import Data.List (intersect, (\\))
import Data.Map qualified as M

type Grid = M.Map (Int, Int) Char

parseInput :: String -> Grid
parseInput text =
  M.fromAscList
    [ ((row, col), c)
      | (row, line) <- zip [0 ..] (lines text),
        (col, c) <- zip [0 ..] line
    ]

data Direction = L | R | U | D deriving (Eq)

allDirections = [L, R, U, D]

move :: Direction -> (Int, Int) -> (Int, Int)
move L (x, y) = (x, y - 1)
move R (x, y) = (x, y + 1)
move U (x, y) = (x - 1, y)
move D (x, y) = (x + 1, y)

opposite :: Direction -> Direction
opposite L = R
opposite R = L
opposite U = D
opposite D = U

-- Just True -> connected
-- Just False -> obstructed
--              (by an obstruction, by the edge of the board
--               or by a trace that doesn't connect in this direction)
-- Nothing -> don't know
traceStatus :: Grid -> (Int, Int) -> Direction -> Maybe Bool
traceStatus g pos d = case M.lookup (move d pos) g of
  Nothing -> Just False
  Just '#' -> Just False
  Just '.' -> Nothing
  Just t -> Just $ t `elem` connectsTo (opposite d)

connectsTo :: Direction -> [Char]
connectsTo L = ['7', 'J', '-']
connectsTo R = ['F', 'L', '-']
connectsTo U = ['L', 'J', '|']
connectsTo D = ['F', '7', '|']

determineTrace :: [Direction] -> Maybe Char
determineTrace [a, b] = Just $ head $ intersect (connectsTo a) (connectsTo b)
determineTrace _ = Nothing

addTraces :: Grid -> Grid
addTraces g = M.union (M.fromAscList newTraces) g
  where
    isConnected pos direction = traceStatus g pos direction == Just True
    isObstructed pos direction = traceStatus g pos direction == Just False

    emptyPositions = [pos | (pos, c) <- M.toList g, c == '.']
    newTraces =
      [ (pos, t)
        | pos <- emptyPositions,
          let connected = filter (isConnected pos) allDirections,
          let obstructed = filter (isObstructed pos) allDirections,
          Just t <-
            [ determineTrace connected,
              determineTrace (allDirections \\ obstructed)
            ]
      ]

addAllTraces :: Grid -> Grid
addAllTraces = fst . head . dropWhile (uncurry (/=)) . pairwise . iterate addTraces
  where
    pairwise = zip <$> id <*> tail

basePrintTime :: Char -> Int
basePrintTime '|' = 2
basePrintTime '-' = 3
basePrintTime 'F' = 5
basePrintTime '7' = 7
basePrintTime 'L' = 11
basePrintTime 'J' = 13
basePrintTime _ = 0

positionFactor :: (Int, Int) -> Int
positionFactor (x, y) = 1 + x + (1000 * y)

totalPrintTime :: Grid -> Int
totalPrintTime g =
  sum [positionFactor pos * basePrintTime t | (pos, t) <- M.toList g]

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ totalPrintTime (addAllTraces input)
