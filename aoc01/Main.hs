-- 
-- Day 1: Dusty shed
--
module Main where

import qualified Data.Map as Map
import           Data.Map (Map)
import           Data.List (sortBy)
import           Data.Function (on)

type Input = [Int]

readInput :: IO Input
readInput = (map read . lines) <$> getContents

main :: IO ()
main = do
  input <- readInput
  let sorted = sortByCounts input
  -- part 1
  print (product (take 3 $ reverse sorted))
  -- part 2
  print (product (take 3 sorted))



sortByCounts :: Input -> [Int]
sortByCounts input = map fst $ sortBy (compare`on`snd) (Map.toList counts)
  where
    counts :: Map Int Int
    counts = Map.fromListWith (+) (zip input (repeat 1))
  
  
