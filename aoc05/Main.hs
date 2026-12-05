---
--- Day 5: Rhythmic Factory ---
---
module Main where

import            Data.IntSet (IntSet)
import qualified  Data.IntSet as IntSet
import            Text.Printf

type Input = [Action]

-- | a button action is a function between integers
type Action = Int -> Int 

-- | all button actions
multiply, divide, append :: Int -> Action
multiply k = (k*)
divide k = (`div`k)
append k n = n*10 + k   -- single digit only

octal, bksp :: Action
octal n = read (printf "%o" n)
bksp = (`div`10)

replace :: Char -> Char -> Action
replace a b n = read (map (\x -> if x==a then b else x) (show n))

-- example from problem statement
sample :: Input
sample = [append 9, multiply 9, divide 2, replace '1' '9', octal, bksp]

-- my input string
input :: Input
input = [ multiply 8, multiply 7, octal, replace '0' '9',
          divide 2, replace '1' '9', bksp, append 3, append 2 ]
          

part1 :: [Action] -> Int
part1 actions = sumSet $ expand $ expand $ expand (IntSet.singleton 0)
  where
    expand :: IntSet -> IntSet
    expand values
      = foldr IntSet.insert values [action val | val <- IntSet.toList values
                                               , action <- actions]
      


part2 :: [Action] -> Int
part2 actions = sumSet $ go (IntSet.singleton 0)
  where
    go values = case expand values of
                  [] -> values
                  xtra -> go (foldr IntSet.insert values xtra)
  
    expand :: IntSet -> [Int]
    expand values
      = [ val' | val <- IntSet.toList values
               , action <- actions
               , let val' = action val,
                     val' <= 9999,
                     val' `IntSet.notMember` values]
  

sumSet :: IntSet -> Int
sumSet = IntSet.foldr (+) 0


main :: IO ()
main = do
  -- Part 1
  print (part1 input)
  -- Part 2 
  print (part2 input) 
