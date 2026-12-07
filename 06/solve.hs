module Main (main) where

import Data.Char (isDigit)
import Data.IntMap qualified as M
import Data.List (foldl', intersect)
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

toGraph :: GridConnections -> M.IntMap [Int]
toGraph = foldl' (flip f) M.empty
  where
    f (x, y) = M.insertWith (++) x [y] . M.insertWith (++) y [x]

type Coords = M.IntMap (Int, Int)

assignCoordinates :: GridConnections -> Coords
assignCoordinates connections =
  let outerPerimeter = fillOuterPerimeter
   in fillRemainingGrid outerPerimeter outerPerimeter
  where
    graph = toGraph connections

    fillOuterPerimeter :: Coords
    fillOuterPerimeter =
      let corners = M.filter ((== 2) . length) graph
          (topLeft, next : _) = head $ M.toList corners
          perim = topLeft : next : zipWith nextOnPerimeter perim (tail perim)
          perimeter = topLeft : takeWhile (/= topLeft) (tail perim)
       in M.fromList $ zip perimeter (assignPerimeterCoords perimeter)
      where
        nextOnPerimeter :: Int -> Int -> Int
        nextOnPerimeter start next =
          let neighbors = graph M.! next
           in head $ filter (\n -> n /= start && length (graph M.! n) < 4) neighbors

        assignPerimeterCoords :: [Int] -> [(Int, Int)]
        assignPerimeterCoords = go (0, 0) (-1, 0)
          where
            go _ _ [] = []
            go (x, y) d (n : ns) =
              let rotate (dx, dy) = (dy, -dx)
                  (dx, dy) = if length (graph M.! n) == 2 then rotate d else d
               in (x, y) : go (x + dx, y + dy) (dx, dy) ns

    fillInnerPerimeter :: Coords -> Coords -> Coords
    fillInnerPerimeter currMap currPerimeter =
      let neighborPairs =
            [ (point, neighbor)
              | point <- M.keys currPerimeter,
                neighbor <- graph M.! point,
                M.notMember neighbor currMap
            ]
       in assignPerimeterCoords neighborPairs
      where
        assignPerimeterCoords :: [(Int, Int)] -> Coords
        assignPerimeterCoords = M.fromList . map assignCoord
          where
            (top, left) = minimum (M.elems currPerimeter)
            (bottom, right) = maximum (M.elems currPerimeter)

            assignCoord (prev, new) =
              let newCoord = case currPerimeter M.! prev of
                    (px, py)
                      | px == top -> (px + 1, py)
                      | px == bottom -> (px - 1, py)
                      | py == left -> (px, py + 1)
                      | py == right -> (px, py - 1)
               in (new, newCoord)

    fillRemainingGrid :: Coords -> Coords -> Coords
    fillRemainingGrid currMap currPerimeter =
      if M.size currPerimeter == 1
        then currMap
        else
          let newPerimeter = fillInnerPerimeter currMap currPerimeter
           in fillRemainingGrid (M.union currMap newPerimeter) newPerimeter

vecFrom :: (Int, Int) -> (Int, Int) -> (Int, Int)
vecFrom (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

move :: (Int, Int) -> (Int, Int) -> (Int, Int)
move (dx, dy) (x, y) = (x + dx, y + dy)

newtype Adjustment = Adjustment Int deriving (Eq, Show)

rotAndFlip :: Adjustment -> (Int, Int) -> (Int, Int)
rotAndFlip (Adjustment 0) (x, y) = (x, y)
rotAndFlip (Adjustment 1) (x, y) = (-x, y) -- flip
rotAndFlip (Adjustment 2) (x, y) = (y, -x) -- 90 degrees
rotAndFlip (Adjustment 3) (x, y) = (-y, -x) -- 90 degrees and flip
rotAndFlip (Adjustment 4) (x, y) = (-x, -y) -- 180 degrees
rotAndFlip (Adjustment 5) (x, y) = (x, -y) -- 180 degrees and flip
rotAndFlip (Adjustment 6) (x, y) = (-y, x) -- 270 degrees
rotAndFlip (Adjustment 7) (x, y) = (y, x) -- 270 degrees and flip

find2026AfterAdjustment :: Coords -> (Int, Int)
find2026AfterAdjustment coords =
  let vecTo2026 = vecFrom (coords M.! 1) (coords M.! 2026)
      shift = vecFrom (coords M.! 1) expectedPosOne
      adj = findAdjustment
   in move shift $ move (rotAndFlip adj vecTo2026) (coords M.! 1)
  where
    expectedPosOne = (47, 30)
    expectedPosTwo = (29, 59)
    expectedPosThree = (56, 35)

    findAdjustment :: Adjustment
    findAdjustment = head $ intersect adj1s adj2s
      where
        v1theirs = vecFrom expectedPosOne expectedPosTwo
        v1ours = vecFrom (coords M.! 1) (coords M.! 2)

        v2theirs = vecFrom expectedPosOne expectedPosThree
        v2ours = vecFrom (coords M.! 1) (coords M.! 3)

        adj1s = waysToAdjust v1ours v1theirs
        adj2s = waysToAdjust v2ours v2theirs

    waysToAdjust :: (Int, Int) -> (Int, Int) -> [Adjustment]
    waysToAdjust v1 v2 = filter ((== v2) . (`rotAndFlip` v1)) allAdjustments
      where
        allAdjustments = map Adjustment [0 .. 7]

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ findCenter input
  -- part 2
  print $ find2026AfterAdjustment $ assignCoordinates input
