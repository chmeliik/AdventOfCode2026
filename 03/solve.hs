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

newtype Vec = Vec (Int, Int)

-- Rotate a vector 90 degrees counter-clockwise
rotate :: Vec -> Vec
rotate (Vec (x, y)) = Vec (-y, x)

move :: Pos -> Vec -> Pos
move (x, y) (Vec (dx, dy)) = (x + dx, y + dy)

-- Return the points that complete the square:
--
--              P3
--            .   .
--          .       .
--        P0         P2
--          .       .
--            .   .
--              P1
--
-- - starts at P0
-- - continues to P1 by following the vector
-- - continues to P2 by rotating the vector 90% counter-clockwise and following it
-- - finishes at P3 by rotating and following the vector again
completeTheSquare :: Pos -> Vec -> [Pos]
completeTheSquare p0 vec = tail points
  where
    vecs = take 3 $ iterate rotate vec
    points = scanl move p0 vecs

countAllSquares :: (Vec -> Bool) -> Forest -> Int
countAllSquares checkAlign forest =
  length
    [ 1
      | (x1, y1) <- S.elems forest,
        (x2, y2) <- S.elems forest,
        -- only look for points in the lower right quadrant below (x1, y1)
        -- to ensure we only look for squares in one direction and don't find the same
        -- square multiple times
        x2 > x1 && y2 >= y1,
        let vec = Vec (x2 - x1, y2 - y1),
        checkAlign vec,
        all (`S.member` forest) (completeTheSquare (x1, y1) vec)
    ]

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ countAllSquares (\(Vec (dx, dy)) -> dx == 0 || dy == 0) input
  -- part 2
  print $ countAllSquares (const True) input
