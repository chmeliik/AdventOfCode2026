module Main (main) where

import Data.Char (isDigit)
import Data.IntSet qualified as S
import Data.List (foldl', foldl1')
import Data.List.NonEmpty qualified as L

type ButtonFunc = (Int -> Int)

append :: Int -> Int -> Int
append n a
  | a < 10 = n * 10 + a
  | otherwise = error "cannot append more than one digit"

fromBase10Digits :: [Int] -> Int
fromBase10Digits = foldl1' append

oct :: Int -> Int
oct = fromBase10Digits . baseNDigits 8

replaceDigit :: (Int, Int) -> Int -> Int
replaceDigit (a, b) n = fromBase10Digits $ map replace $ baseNDigits 10 n
  where
    replace d = if d == a then b else d

baseNDigits :: Int -> Int -> [Int]
baseNDigits base = reverse . reversedDigits
  where
    reversedDigits num
      | num < base = [num]
      | otherwise =
          let (d, m) = num `divMod` base
           in m : reversedDigits d

parseInput :: String -> [ButtonFunc]
parseInput = map parseFn . words
  where
    parseFn s = case init $ tail s of
      "oct" -> oct
      "bksp" -> (`div` 10)
      '*' : num -> (* read num)
      '/' : num -> (`div` read num)
      other -> case groupWith isDigit other of
        [num] -> (`append` read num)
        [n1, "->", n2] -> replaceDigit (read n1, read n2)

    groupWith f = map L.toList . L.groupWith f

reachableIn3Steps :: [ButtonFunc] -> S.IntSet
reachableIn3Steps buttons = S.insert 0 $ reachableIn 3 0
  where
    reachableIn 0 startNum = S.singleton startNum
    reachableIn maxSteps startNum = do
      let reachableIn1 = S.fromList $ map ($ startNum) buttons
      let reachableInN = map (reachableIn $ maxSteps - 1) (S.elems reachableIn1)
      foldl' S.union reachableIn1 reachableInN

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ sum $ S.elems (reachableIn3Steps input)
