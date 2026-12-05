---
--- Day 3: Foggy Forest ---
---

module Main where

import           Data.Set (Set)
import qualified Data.Set as Set

type Coord = (Int,Int)
type Vec = Coord
type Input = Set Coord

readInput :: IO Input
readInput = do
  txt <- getContents
  return $ Set.fromList [ (i,j)
                        | (i,line) <- zip [0..] (lines txt),
                          (j, x) <- zip [0..] line, x == '#' ]

dimensions :: Input -> (Int,Int)
dimensions coords = (mx, my)
  where mx = Set.foldr (max.fst) 0 coords
        my = Set.foldr (max.snd) 0 coords


-- Part 1
squares :: Input -> [[Coord]]
squares coords
  = [ [(x,y),(x,y'),(x',y),(x',y')]
    | (x,y) <- Set.toList coords,
      k <- [1..min (mx-x) (my-y)],
      let x' = x+k, let y'=y+k,
      (x,y') `Set.member`coords,
      (x',y) `Set.member`coords,
      (x',y') `Set.member`coords
    ]
  where (mx,my) = dimensions coords

-- Part 2
squares' :: Input ->  [[Coord]]
squares' coords
  = [[c1,c2,c3,c4]
    | c1 <- Set.toList coords,
      k <- [1..min mx my],
      dy <- [0..k-1], let dx=k-dy, 
      let v = (dx,dy),
      let c2 = c1`add` v,
      let c3 = c2 `add` (rot v),
      let c4 = c3 `add` (rot (rot v)),
      c2 `Set.member`coords,
      c3 `Set.member`coords,
      c4 `Set.member`coords
    ] 
  where (mx,my) = dimensions coords


add :: Coord -> Vec -> Coord
add (x,y) (dx,dy) = (x+dx,y+dy)

rot :: Vec -> Vec
rot (dx,dy) = (dy,-dx)



main :: IO ()
main = do
  coords <- readInput
  print (length $ squares coords)
  print (length $ squares' coords)  
 
