---
--- Day 2: Fulminating Farmland ---
---

module Main where

import Data.Maybe (fromMaybe)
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
      let (ps,ps') = span (\(x,d) -> d/=6 ) [(x, distance current x) | x<-xs]
          (m,d) = maximumBy (compare`on`snd) (take 1 ps' ++ ps)
          xs' = delete m xs
      in d + go xs' m
      

