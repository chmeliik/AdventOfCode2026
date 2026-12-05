module Main (main) where

import Control.Monad (zipWithM)
import Data.Foldable (foldlM)
import Data.Maybe (isJust)

parseInput :: String -> [String]
parseInput = lines

-- unify "rgb" "rgb" = Just "rgb"
-- unify "r?b" "rg?" = Just "rgb"
-- unify "r?b" "r??" = Just "r?b"
-- unify "rgb" "r"   = Just "r"
-- unify "r?b" "r?g" = Nothing
unify :: String -> String -> Maybe String
unify = zipWithM unifyC
  where
    unifyC :: Char -> Char -> Maybe Char
    unifyC '?' c = Just c
    unifyC c '?' = Just c
    unifyC c1 c2
      | c1 == c2 = Just c1
      | otherwise = Nothing

unifyAll :: [String] -> Maybe String
unifyAll (x : xs) = foldlM unify x xs

groupsOf :: Int -> [a] -> [[a]]
groupsOf _ [] = []
groupsOf n xs = take n xs : groupsOf n (drop n xs)

minInstructionsNeeded :: String -> Int
minInstructionsNeeded barcode = head $ filter satisfiableN [1 .. length barcode]
  where
    satisfiableN :: Int -> Bool
    satisfiableN n = isJust $ unifyAll $ groupsOf n barcode

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  -- part 1
  print $ sum $ map minInstructionsNeeded input
  -- part 2
  print $ minInstructionsNeeded (concat input)
