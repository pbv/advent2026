---
--- Day 2: Fulminating Farmland ---
---

module Main where

import Data.List (maximumBy, delete)
import Data.Function (on)

type Input = [Char]

main :: IO ()
main = do
  prog <- getLine
  print (part1 prog)
  print (part2 prog)



waypoints :: [Char]
waypoints = cycle "roygbv"

part1 :: Input -> Int
part1 input = go input waypoints 
  where
    go (x:xs) (_:wps) = n + go xs wps'
      where n    = 1 + length (takeWhile (/=x) wps)
            wps' = dropWhile  (/=x) wps
    go _     _   = 0
            

distance :: Char -> Char -> Int
distance x y
  = 1 + (length $ takeWhile (/=y) $ drop 1 $ dropWhile (/=x) waypoints)
    
  
part2 :: Input -> Int
part2 input = go input 'r'
  where 
    go []     _       = 0
    go [x]    current = distance current x
    go xs     current =
      let 
        (m,d) = maximumBy (compare`on`snd) [(x,distance current x) | x <- prefix current xs]           
      in d + go (delete m xs) m
      

-- find the prefix until the first occurence of a character (if it occurs)
prefix :: Char -> [Char] -> [Char]
prefix c xs = take 1 xs'' ++ xs'
  where (xs',xs'') = span (/=c) xs
