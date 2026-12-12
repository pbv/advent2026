---
--- Day 11: Sprawling Warehouse ---
---
module Main where

import           Text.ParserCombinators.ReadP hiding (get)
import           Data.Char
import           Data.List (sort, sortBy)
import           Data.Function (on)

import           Test.QuickCheck


data Instr = Instr Op (Maybe Cond)
  deriving Show

data Op = Add Int    --- acc + n
        | Sub Int    --- n - acc
        deriving Show

data Cond = IfGT Int  -- acc > n
          | IfLT Int  -- acc < n
          deriving Show


type Input = [Instr]

example = [Instr (Add 48) (Just (IfLT 460)),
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
           Instr (Add (-359)) Nothing
          ]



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

--
-- Part 1: forward interpreter
--
interpret :: Instr -> Int -> Int
interpret (Instr op Nothing) s = 
  update op s
interpret (Instr op (Just cond)) s 
  | evalc cond s = update op s
  | otherwise    = s

update :: Op -> Int -> Int
update (Add n) s = n+s
update (Sub n) s = n-s

evalc :: Cond -> Int -> Bool
evalc (IfGT n) s = s>n
evalc (IfLT n) s = s<n

part1 :: Input -> Int
part1 prog = loop prog 2026
  where
    loop []     s = s
    loop (i:is) s = loop is $! (interpret i s)

--
-- Part 2
-- backward interpreter, naive solution
-- too slow for large inputs

backwards :: Instr -> Int -> [Int]
backwards (Instr op (Just cond)) s
  = [s' | let s'=invert op s, evalc cond s']
    ++
    [s | not (evalc cond s)]
backwards (Instr op Nothing) s = 
  [invert op s]

invert :: Op -> Int -> Int
invert (Add n) s = s-n
invert (Sub n) s = n-s

part2 :: Input -> Int
part2 prog = length $ loop (reverse prog) [2026]
  where
    loop [] states     = states
    loop (i:is) states = loop is [s' | s<-states, s'<-backwards i s]

--
-- Part 2
-- Improved version with intervals
--
data Range = Range !Int !Int
  deriving Show

size :: Range -> Int
size (Range lo hi) | lo<=hi = hi-lo+1
                   | otherwise = 0

lowerBound, upperBound :: Range -> Int
lowerBound (Range lo _) = lo
upperBound (Range _ hi) = hi

nonEmpty :: Range -> Bool
nonEmpty (Range lo hi) = lo <= hi

inside :: Int -> Range -> Bool
inside x r = lowerBound r <= x && x <= upperBound r

-- this gives a range with reversed bound order if the intersection is empty
intersect :: Range -> Range -> Range
intersect (Range l1 h1) (Range l2 h2) = Range (max l1 l2) (min h1 h2)

-- coalesce ranges; assumes the ranges are ordered by lower bounds
coalesce :: [Range] -> [Range]
coalesce (r1:r2:rs)
  | upperBound r1 + 1 < lowerBound r2 = r1 : coalesce (r2:rs)
  | otherwise =
      let r = Range (lowerBound r1) (max (upperBound r1) (upperBound r2))
      in coalesce (r : rs)
coalesce rs = rs  

normalize :: [Range] -> [Range]
normalize
  = coalesce . sortBy (compare`on`lowerBound) . filter nonEmpty

{-
Very annoying case analysis
From https://www.reddit.com/user/jwezorek/

Forward instruction 	        If it ran 	                        If it was skipped
acc2 = acc1 + A if acc1 < B 	acc1 = acc2 - A if acc2 - A < B 	acc1 = acc2 if acc2 >= B
acc2 = acc1 + A if acc1 > B 	acc1 = acc2 - A if acc2 - A > B 	acc1 = acc2 if acc2 <= B
acc2 = A - acc1 if acc1 < B 	acc1 = A - acc2 if A - acc2 < B 	acc1 = acc2 if acc2 >= B
acc2 = A - acc1 if acc1 > B 	acc1 = A - acc2 if A - acc2 > B 	acc1 = acc2 if acc2 <= B

-}

backwards' :: Instr -> Range -> [Range]
backwards' (Instr (Add a) Nothing) r = [update' (Add (-a)) r]
backwards' (Instr (Sub a) Nothing) r = [update' (Sub a) r]
backwards' (Instr (Add a) (Just (IfLT b))) r
  =  [ update' (Add (-a)) (r `intersect` Range minBound (a+b-1))
     , r `intersect` Range b maxBound ]
backwards' (Instr (Add a) (Just (IfGT b))) r
  =  [ update' (Add (-a)) (r `intersect` Range (a+b+1) maxBound)
     , r `intersect` Range minBound b ]
backwards' (Instr (Sub a) (Just (IfLT b))) r
  =  [ update' (Sub a) (r `intersect` Range (a-b+1) maxBound)
     , r `intersect` Range b maxBound ]
backwards' (Instr (Sub a) (Just (IfGT b))) r
  = [ update' (Sub a) (r `intersect` Range minBound (a-b-1))
    , r `intersect` Range minBound b ]
    

update' :: Op -> Range -> Range
update' (Add n) (Range lo hi) = Range (lo+n) (hi+n)
update' (Sub n) (Range lo hi) = Range (n-hi) (n-lo)

part2' :: Input -> Int
part2' prog = sum $ map size $ loop (reverse prog) [Range 2026 2026]
  where
    loop []     ranges = normalize ranges
    loop (i:is) ranges 
      = let next = normalize [s' | s <- ranges, s'<- backwards' i s ]
        in loop is next



main :: IO ()
main = do
  prog <- readInput
  -- Part 1
  print (part1 prog)
  -- Part 2
  print (part2' prog)


---------------------------------------------------------------
-- QuickCheck tests
---------------------------------------------------------------
instance Arbitrary Instr where
  arbitrary = Instr <$> arbitrary <*> arbitrary

instance Arbitrary Op where
  arbitrary = oneof [ Add <$> arbitrary,
                      Sub <$> arbitrary ]

instance Arbitrary Cond where
  arbitrary = oneof [ IfGT <$> arbitrary,
                      IfLT <$> arbitrary ]

instance Arbitrary Range where
  arbitrary = do
    a <- arbitrary
    NonNegative b <- arbitrary
    return (Range a (a+b))

genFromRange :: Range -> Gen Int
genFromRange (Range lo hi) = choose (lo,hi)

prop_backwards_correct :: Instr -> Range -> Property
prop_backwards_correct instr output
  = let input = normalize (backwards' instr output)
    in not (null input) ==> 
      forAll (elements input) $ \r ->
      forAll (genFromRange r) $ \s ->
      interpret instr s `inside` output

