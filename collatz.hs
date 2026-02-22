collatz :: Integer -> [Integer]
collatz 1 = [1]
collatz x
  | even x = x : collatz (x `div` 2)
  | otherwise = x : collatz (3 * x + 1)

getMax y = foldl (flip $ max . length) 0 [collatz x | x <- [1 .. y]]

-- Given an upper bound, finds the integer that produces the longest collatz sequence (i.e. 30 -> 27)
maxCollatzSeq y = flip filter [collatz x | x <- [1 .. y]] $ (== getMax y) . length

maxCollatz x = head $ maxCollatzSeq x
