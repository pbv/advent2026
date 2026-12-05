---
--- Day 4: Perilous Pier ---
---

module Main where

import           Data.List

type Input = [String]   -- 
type Prog = String      -- a program is also a string

readInput :: IO Input
readInput = lines <$> getContents

chunks :: Int -> [a] -> [[a]]
chunks n [] = []
chunks n xs = take n xs : chunks n (drop n xs)

shortest :: String -> Int
shortest xs = head [ k
                   | k <- [1..n],
                     let cs = chunks k xs,
                     all match (transpose cs)
                   ]
      where n = length xs

match :: [Char] -> Bool
match xs = allEqual (filter (/='?') xs)

allEqual :: [Char] -> Bool
allEqual (x:xs) = all (==x) xs
allEqual [] = True


main :: IO ()
main = do
  input <- readInput
  -- Part 1
  print (sum $ map shortest input)
  -- Part 2 
  print (shortest $ concat input)
