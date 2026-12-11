module Main (main) where

import Data.Function ((&))
import Data.List (find, intersect, (\\))
import Data.Map qualified as M
import Data.Maybe (fromJust, listToMaybe, mapMaybe)

type Pos = (Int, Int)

type Grid = M.Map Pos Char

parseInput :: String -> Grid
parseInput text =
  M.fromAscList
    [ ((row, col), c)
      | (row, line) <- zip [0 ..] (lines text),
        (col, c) <- zip [0 ..] line
    ]

data Direction = L | R | U | D deriving (Eq)

allDirections = [L, R, U, D]

move :: Direction -> Pos -> Pos
move L (x, y) = (x, y - 1)
move R (x, y) = (x, y + 1)
move U (x, y) = (x - 1, y)
move D (x, y) = (x + 1, y)

opposite :: Direction -> Direction
opposite L = R
opposite R = L
opposite U = D
opposite D = U

connectsTo :: Direction -> [Char]
connectsTo L = ['7', 'J', '-']
connectsTo R = ['F', 'L', '-']
connectsTo U = ['L', 'J', '|']
connectsTo D = ['F', '7', '|']

getTrace :: Direction -> Direction -> Char
getTrace a b = head $ intersect (connectsTo a) (connectsTo b)

data Surroundings = Surroundings
  { connected :: [Direction],
    obstructed :: [Direction],
    unknown :: [Direction]
  }

getSurroundings :: Grid -> Pos -> Surroundings
getSurroundings g pos =
  Surroundings
    { connected = directionsWithStatus (Just True),
      obstructed = directionsWithStatus (Just False),
      unknown = directionsWithStatus Nothing
    }
  where
    -- Just True -> connected
    -- Just False -> obstructed
    --              (by an obstruction, by the edge of the board
    --               or by a trace that doesn't connect in this direction)
    -- Nothing -> don't know
    traceStatus :: Direction -> Maybe Bool
    traceStatus d = case M.lookup (move d pos) g of
      Nothing -> Just False
      Just '#' -> Just False
      Just '.' -> Nothing
      Just t -> Just $ t `elem` connectsTo (opposite d)

    directions = [(direction, traceStatus direction) | direction <- allDirections]

    directionsWithStatus :: Maybe Bool -> [Direction]
    directionsWithStatus s = map fst $ filter ((== s) . snd) directions

possibleTraces :: Surroundings -> [Char]
possibleTraces s = case s of
  Surroundings {connected = [a, b]} -> [getTrace a b]
  Surroundings {obstructed = [a, b]} -> [getTrace c d]
    where
      [c, d] = allDirections \\ [a, b]
  Surroundings {connected = [a], unknown = bs} -> [getTrace a b | b <- bs]
  Surroundings {unknown = as} ->
    [getTrace a b | (i, a) <- zip [0 ..] as, (j, b) <- zip [0 ..] as, j > i]

addTraces :: Grid -> Grid
addTraces g = M.union (M.fromAscList newTraces) g
  where
    unambiguousTrace :: Pos -> Maybe Char
    unambiguousTrace pos = case possibleTraces (getSurroundings g pos) of
      [t] -> Just t
      _ -> Nothing

    emptyPositions = [pos | (pos, c) <- M.toList g, c == '.']
    newTraces = [(pos, t) | pos <- emptyPositions, Just t <- [unambiguousTrace pos]]

addAllTraces :: Grid -> Grid
addAllTraces = fst . head . dropWhile (uncurry (/=)) . pairwise . iterate addTraces
  where
    pairwise = zip <$> id <*> tail

completeTheCircuit :: Grid -> Maybe Grid
completeTheCircuit g = completed
  where
    emptyPositions = [pos | (pos, c) <- M.toList g, c == '.']
    completed =
      if null emptyPositions
        then Just g
        else completeFrom (head emptyPositions)

    completeFrom :: Pos -> Maybe Grid
    completeFrom pos = listToMaybe completeCircuits
      where
        completeCircuits =
          possibleTraces (getSurroundings g pos)
            & map addTraceAndResolve
            & filter (not . hasIncompleteLoop)
            & mapMaybe completeTheCircuit

        addTraceAndResolve :: Char -> Grid
        addTraceAndResolve t = addAllTraces $ M.insert pos t g

        hasIncompleteLoop :: Grid -> Bool
        hasIncompleteLoop g2 = any isLoop newlyAdded
          where
            newlyAdded = [p | ((p, t1), t2) <- zip (M.toList g2) (M.elems g), t1 /= t2]

            isLoop pos =
              let (line, loops) = followCircuit g2 pos
               in (loops && length line < numPassableTiles)

        numPassableTiles = length $ filter (/= '#') (M.elems g)

-- Follow the circuit starting at Pos in an arbitrary direction.
-- Report the positions passed through and whether the circuit is a loop.
followCircuit :: Grid -> Pos -> ([Pos], Bool)
followCircuit g pos = case connected (getSurroundings g pos) of
  [] -> ([pos], False)
  (d : _) -> followDirection pos d
  where
    followDirection pos d = (pos : nonLooping, not (null looping))
      where
        line = followDirection' (move d pos) d
        (nonLooping, looping) = break (== pos) line

    followDirection' pos d =
      pos : case find (/= opposite d) (connected (getSurroundings g pos)) of
        Nothing -> []
        Just d' -> followDirection' (move d' pos) d'

basePrintTime :: Char -> Int
basePrintTime '|' = 2
basePrintTime '-' = 3
basePrintTime 'F' = 5
basePrintTime '7' = 7
basePrintTime 'L' = 11
basePrintTime 'J' = 13
basePrintTime _ = 0

positionFactor :: Pos -> Int
positionFactor (x, y) = 1 + x + (1000 * y)

totalPrintTime :: Grid -> Int
totalPrintTime g =
  sum [positionFactor pos * basePrintTime t | (pos, t) <- M.toList g]

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ totalPrintTime (addAllTraces input)
  -- part 2
  print $ totalPrintTime $ fromJust $ completeTheCircuit (addAllTraces input)
