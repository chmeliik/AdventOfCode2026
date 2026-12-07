module Main (main) where

import Data.Map qualified as M

data LocationInstr
  = Position (Int, Int)
  | Instr (InstrMap -> (Int, Int))

type InstrMap = M.Map String LocationInstr

getPos :: String -> InstrMap -> (Int, Int)
getPos loc m = case m M.! loc of
  Position (x, y) -> (x, y)
  Instr f -> f m

between :: String -> String -> InstrMap -> (Int, Int)
between a b m = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)
  where
    (x1, y1) = getPos a m
    (x2, y2) = getPos b m

from :: String -> (Int, Int) -> InstrMap -> (Int, Int)
from a (dx, dy) m = (x + dx, y + dy)
  where
    (x, y) = getPos a m

parseInput :: String -> InstrMap
parseInput = M.fromList . map parseLine . lines
  where
    parseLine line =
      let (loc : tail) = words line
          instr = case tail of
            ["is", "at", pos] -> Position (readPair pos)
            ["is", vec, "from", loc] -> Instr (from loc (readPair vec))
            ["is", "between", l1, "and", l2] -> Instr (between l1 l2)
       in (loc, instr)

    readPair :: String -> (Int, Int)
    readPair s = (readWhileIgnoringPlus x1, readWhileIgnoringPlus x2)
      where
        (x1, _ : x2) = break (== ',') s
        readWhileIgnoringPlus = read . dropWhile (== '+')

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ getPos "SHOVEL" input
