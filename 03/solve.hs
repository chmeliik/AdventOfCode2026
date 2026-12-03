module Main (main) where

import Data.Foldable (maximumBy)
import Data.Ord (comparing)
import Data.Set qualified as S

type Pos = (Int, Int) -- (row, col)

type Forest = S.Set Pos

parseInput :: String -> Forest
parseInput grid =
  S.fromList
    [ (row, col)
      | (row, line) <- zip [0 ..] (lines grid),
        (col, char) <- zip [0 ..] line,
        char == '#'
    ]

-- With the top left tree being (0, 0), get (bottommost row + 1, rightmost column + 1)
size :: Forest -> (Int, Int)
size forest = (maxWith fst trees + 1, maxWith snd trees + 1)
  where
    trees = S.elems forest

    maxWith :: (Ord a) => (b -> a) -> [b] -> a
    maxWith f = f . maximumBy (comparing f)

-- Get the positions that make up the following square:
--
-- P0 . . P3
-- .       .
-- .       .
-- P1 . . P2
--
-- P0 is the input position, returns [P1, P2, P3]
-- Distance between successive positions in the square is N.
squareOfSize :: Int -> Pos -> [Pos]
squareOfSize n (row, col) =
  [(row + n, col), (row + n, col + n), (row, col + n)]

countAllSquares :: Forest -> Int
countAllSquares forest =
  length
    [ pos
      | pos <- S.elems forest,
        squareSize <- [1 .. distanceFromBound pos],
        all (`S.member` forest) (squareOfSize squareSize pos)
    ]
  where
    (rowBound, colBound) = size forest
    distanceFromBound (row, col) = min (rowBound - row) (colBound - col) - 1

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ countAllSquares input
