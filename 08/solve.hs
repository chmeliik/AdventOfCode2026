module Main (main) where

parseInput :: String -> (String, Int, Int)
parseInput text = (seed, read start, read len)
  where
    [seedLine, startLine, lengthLine] = lines text
    [_, seed] = words seedLine
    [_, _, start] = words startLine
    [_, _, len] = words lengthLine

-- How many steps does it take to add the desired length (D) to the password?
-- Step N adds N character to the password.
-- Steps 1 through N therefore add (sum [1..N]) = (N^2 + N) / 2.
-- So we're solving the equation: (N^2 + N) / 2 >= D.
--
-- After translating to quadratic form, the (in)equation is N^2 + N - 2D >= 0.
-- Take the positive answer to this equation: (-1 + sqrt(1 + 8D)) / 2
-- and round it up, since we're looking for a greater or equal result.
stepsNeeded :: Int -> Int
stepsNeeded d = ceiling $ ((-1) + sqrt (1 + 8 * d')) / 2
  where
    d' = fromIntegral d

sum1toN :: Int -> Int
sum1toN n = (n ^ 2 + n) `div` 2

getPassword :: String -> Int -> Int -> String
getPassword seed start len =
  if start + len <= length seed
    then take len $ drop start seed
    else do
      let n = stepsNeeded (start + len - length seed)
          totalLen = sum1toN n + length seed
          -- The last chunk of the string was created by copying and reversing
          -- a "source chunk" of length N starting at index N-1.
          lengthWithoutLastChunk = totalLen - n
          startOfSourceChunk = n - 1
          -- We're looking for the reversed password in the source chunk.
          -- The distance from the start of the source chunk to the start of
          -- the reversed password equals the distance from end of the password
          -- to the end of the whole string.
          offsetInSourceChunk = totalLen - (start + len)
          startInSourceChunk = startOfSourceChunk + offsetInSourceChunk

      -- Now there's two possibilities. Either the password is entirely contained
      -- within the last chunk, in which case simply find the reversed password
      -- in the source chunk, reverse it and voila.
      --
      -- Or we can be on the boundary between chunks, where only the suffix
      -- of the password was added in this step, and its prefix was added in one
      -- or more previous steps. In that case, get the prefix of the password
      -- from its actual position, then get the reversed suffix from the source chunk,
      -- reverse it and append it.
      if start >= lengthWithoutLastChunk
        then reverse $ getPassword seed startInSourceChunk len
        else
          let prefixLen = lengthWithoutLastChunk - start
              prefix = getPassword seed start prefixLen
              suffix = reverse $ getPassword seed startInSourceChunk (len - prefixLen)
           in prefix ++ suffix

main :: IO ()
main = do
  (seed, start', len) <- parseInput <$> readFile "input.txt"
  let start = start' - 1 -- getPassword is 0-indexed
  -- part 1
  putStrLn $ getPassword seed start len
  -- part 2
  putStrLn $ getPassword seed (start + (10 ^ 14)) len
