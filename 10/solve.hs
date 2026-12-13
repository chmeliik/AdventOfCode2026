module Main (main) where

import Data.Array qualified as A
import Data.List.NonEmpty qualified as L
import Data.Sequence (ViewL ((:<)), (><))
import Data.Sequence qualified as SQ
import Data.Set qualified as S

type Pos = (Int, Int)

data Ground = Crystal | Path | Shelter deriving (Eq)

type Terrain = A.Array Pos Ground

data Region = Region {terrain :: Terrain, robots :: [Pos]}

parseInput :: String -> [Region]
parseInput = map parseRegion . filter (not . all null) . groupWith null . lines
  where
    groupWith f = map L.toList . L.groupWith f

    parseRegion :: [String] -> Region
    parseRegion lines = Region terrain robots
      where
        chars =
          [ ((row, col), c)
            | (row, line) <- zip [0 ..] lines,
              (col, c) <- zip [0 ..] line
          ]
        robots = [pos | (pos, c) <- chars, c == '@']
        terrain =
          A.array
            ((0, 0), maximum (map fst chars))
            [(pos, parse c) | (pos, c) <- chars]

    parse '#' = Crystal
    parse 'S' = Shelter
    parse _ = Path

shortestPathToShelter :: Terrain -> Pos -> Int
shortestPathToShelter terrain startPos =
  bfs (SQ.fromList [(0, startPos)]) (S.singleton startPos)
  where
    bfs :: SQ.Seq (Int, Pos) -> S.Set Pos -> Int
    bfs queue seen =
      if terrain A.! pos == Shelter
        then depth
        else bfs queue'' seen'
      where
        (depth, pos) :< queue' = SQ.viewl queue
        neighbors =
          [ pos'
            | pos' <- around pos,
              S.notMember pos' seen,
              terrain A.! pos /= Crystal
          ]
        seen' = S.union seen (S.fromList neighbors)
        queue'' = queue' >< SQ.fromList (map (depth + 1,) neighbors)

        around (x, y) = [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]

instructionsForRegion :: Region -> Int
instructionsForRegion r = sum $ map (shortestPathToShelter (terrain r)) (robots r)

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ product (map instructionsForRegion input)
