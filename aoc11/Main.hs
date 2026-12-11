{-# LANGUAGE FlexibleContexts #-}
---
--- Day 11: Sprawling Warehouse ---
---
module Main where

import           Text.ParserCombinators.ReadP hiding (get)
import           Control.Applicative
import           Control.Monad
import           Control.Monad.State
import           Data.Char
import qualified Data.Set as Set

data Instr = Instr Op (Maybe Cond)
  deriving Show

data Op = Add Int    --- acc + n
        | Sub Int    --- n - acc
        deriving Show

data Cond = IfGT Int  -- acc > n
          | IfLT Int  -- acc < n
          deriving Show


type Input = [Instr]

sample = [Instr (Add 48) (Just (IfLT 460)),
          Instr (Sub 1538) Nothing,
          Instr (Sub 2109) (Just (IfGT 1055)),
          Instr (Add 513) Nothing,
          Instr (Add (-8)) (Just (IfGT 1554)),
          Instr (Sub 3937) Nothing,
          Instr (Sub 4773) (Just (IfGT 2385)),
          Instr (Add 1) (Just (IfGT 2380)),
          Instr (Sub 4765) (Just (IfLT 2382)),
          Instr (Add (-1)) (Just (IfLT 2384)),
          Instr (Sub 4769) (Just (IfLT 2385)),
          Instr (Add (-359)) Nothing]



-- parse the input
readInput :: IO Input
readInput = do
  txt <- getContents
  return (map parseLine $ lines txt)


parseLine :: String -> Instr
parseLine txt = case readP_to_S instruction txt of
                  ((i,""):_) -> i
                  _ -> error ("parse error: " ++ show txt)


instruction = do
  _ <- string "acc = "
  op <- operation
  skipSpaces
  cond <- condition
  skipSpaces
  return (Instr op cond)

operation = choice [ do _ <- string "acc + "
                        n <- number
                        return (Add n)
                   , do n <- number
                        _ <- string " - acc"
                        return (Sub n)
                   ]
  
number :: ReadP Int
number = do
  s <- option 1 sign
  xs <- munch1 isDigit
  return (s * read xs)

sign :: ReadP Int
sign = (char '+' >> return 1) <++ 
       (char '-' >> return (-1))

condition :: ReadP (Maybe Cond)
condition = do _ <- string "if acc < "
               n <- number
               return (Just (IfLT n))
            <++
            do _ <- string "if acc > "
               n <- number
               return (Just (IfGT n))
            <++
            return Nothing


-- Part 1
interpret :: Instr -> State Int ()
interpret (Instr op Nothing) = do
  update op
interpret (Instr op (Just cond)) = do
  b <- evalc cond
  when b (update op)

update :: Op -> State Int ()
update (Add n) = modify (\s -> n+s)
update (Sub n) = modify (\s -> n-s)

evalc :: MonadState Int m => Cond -> m Bool
evalc (IfGT n) = do s <- get; return (s>n)
evalc (IfLT n) = do s <- get; return (s<n)

part1 :: Input -> Int
part1 prog = evalState (mapM_ interpret prog >> get) 2026

-------------------------------------------------------------------
-- Part 2
-- interpret the program backwards

backwards :: Instr -> StateT Int [] ()
backwards (Instr op (Just cond))
  = do { update' op
       ; c <- evalc cond
       ; guard c
       }
    <|> do { c <- evalc cond
           ; guard (not c)
           }
  
backwards (Instr op Nothing) = do
  update' op

update' :: Op -> StateT Int [] ()
update' (Add n) = modify (\s -> s-n)
update' (Sub n) = modify (\s -> n-s)


part2 :: Input -> [Int]
part2 prog
  = Set.toList $ Set.fromList $
    evalStateT (mapM_ backwards (reverse prog) >> get) 2026



main :: IO ()
main = do
  prog <- readInput
  -- Part 1
  print (part1 prog)
  --- Part 2
  print (part2 prog)
