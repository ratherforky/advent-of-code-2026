{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE InstanceSigs #-}
module Day11 where

import AoCPrelude
import Test.QuickCheck (quickCheck, Arbitrary(..), Gen, suchThat)

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359
"""

data InstrType = Add Int | SubFrom Int deriving Show
data Guard = NoGuard | Guard Ineq Int deriving Show
data Ineq = LT' | GT' deriving Show

data Instr = Instr InstrType Guard deriving Show
type Instrs = [Instr]

-- inputP :: Parser [Instr]
-- inputP = 

ineqP :: Parser Ineq
-- ineqP = char '<' *> pure LT'
ineqP = LT' <$ tok "<"
    <|> GT' <$ tok ">"

-- >>> parseMaybe ineqP "<"
-- Just LT'
-- >>> parseMaybe ineqP ">"
-- Just GT'


guardP :: Parser Guard
guardP = Guard <$ tok "if acc" <*> ineqP <*> intSigned 
     <|> pure NoGuard

-- >>> parseMaybe guardP "if acc < 460"
-- Just (Guard LT' 460)

-- >>> parseMaybe guardP "\n"
-- Just NoGuard

instrTypeP :: Parser InstrType
instrTypeP
  =  Add <$  tok "acc +" <*> intSigned
 <|> SubFrom <$> intSigned <* tok "- acc"

-- >>> parseMaybe instrTypeP "acc + 48"
-- Just (Add 48)
-- >>> parseMaybe instrTypeP "4769 - acc"
-- Just (SubFrom 4769)
-- >>> parseMaybe instrTypeP "acc + -359"
-- Just (Add (-359))

instrP :: Parser Instr
instrP = Instr <$ tok "acc =" <*> instrTypeP <*> guardP

-- >>> parseMaybe instrP "acc = acc + 48 if acc < 460"
-- Just (Instr (Add 48) (Guard LT' 460))
-- >>> parseMaybe instrP "acc = 4773 - acc if acc > 2385"
-- Just (Instr (SubFrom 4773) (Guard GT' 2385))

instrsP :: Parser Instrs
instrsP = everyLine instrP

-- >>> parseMaybe instrsP egInput
-- Just [Instr (Add 48) (Guard LT' 460),Instr (SubFrom 1538) NoGuard,Instr (SubFrom 2109) (Guard GT' 1055),Instr (Add 513) NoGuard,Instr (Add (-8)) (Guard GT' 1554),Instr (SubFrom 3937) NoGuard,Instr (SubFrom 4773) (Guard GT' 2385),Instr (Add 1) (Guard GT' 2380),Instr (SubFrom 4765) (Guard LT' 2382),Instr (Add (-1)) (Guard LT' 2384),Instr (SubFrom 4769) (Guard LT' 2385),Instr (Add (-359)) NoGuard]

------------
-- Task 1 --
------------

-- >>> task1 egInput
-- 3545

task1 :: String -> Int
task1 = parseInput instrsP .> applyInstrs 2026


applyInstrs :: Int -> [Instr] -> Int
applyInstrs = foldl' f
  where
    f :: Int -> Instr -> Int
    f acc (Instr op cond)
      | condHolds acc cond = applyOp acc op
      | otherwise          =  acc

applyOp :: Int -> InstrType -> Int
applyOp acc op = case op of
  SubFrom x -> x - acc
  Add x -> acc + x

condHolds :: Int -> Guard -> Bool
condHolds _    NoGuard      = True
condHolds acc (Guard LT' y) = acc < y
condHolds acc (Guard GT' y) = acc > y


runTask1 :: IO Int
runTask1 = runDay 11 task1

-- >>> runTask1
-- 723411082

------------
-- Task 2 --
------------


-- >>> task2 egInput
-- 40

-- There's an exponential blowup of the state space and memory usage
-- if you do it `Int` by `Int`. To keep the computation tractable,
-- we keep track of intervals instead, since many valid solutions are
-- contiguous with one another.

task2 :: String -> Int
task2 str
  = reverse instrs
    |> foldl' f [(2026, 2026)]
    |> map intervalSize
    |> sum
  where
    instrs = parseInput instrsP str

    f :: [(Int, Int)] -> Instr -> [(Int, Int)]
    f accs (Instr op cond)
      = mergeIntervals $ do -- List as non-determinism monad
          acc@(lb,ub) <- accs
          let accRev@(lbRev,ubRev) = applyRevOp acc op
          case cond of
            NoGuard     -> [accRev]
            Guard LT' y -> concat [ [ accRev         | ubRev < y]
                                  , [ (lbRev, y - 1) | lbRev < y && y <= ubRev ]
                                  , [ (y, ub)        | ub   >= y && y > lb]
                                  , [ acc            | lb   >= y]
                                  ]
            Guard GT' y -> concat [ [ accRev         | lbRev > y]
                                  , [ (y + 1, ubRev) | lbRev <= y && y < ubRev ]
                                  , [ (lb, y)        | ub   > y && y >= lb]
                                  , [ acc            | ub   <= y]
                                  ]

intervalSize :: (Int,Int) -> Int
intervalSize (lb, ub) = 1 + ub - lb

applyRevOp :: (Int,Int) -> InstrType -> (Int,Int)
applyRevOp (lb,ub) op = case op of
  SubFrom x -> (x - ub, x - lb)
  Add x -> (lb - x, ub - x)

mergeIntervals :: [(Int,Int)] -> [(Int,Int)]
mergeIntervals
  = sort .> foldr f []
  where
    f :: (Int, Int) -> [(Int, Int)] -> [(Int, Int)]
    f (lb,ub) [] = [(lb,ub)]
    f (lb,ub) ((lb',ub'):bs)
      | ub + 1 < lb' || lb - 1 > ub' = (lb,ub) : (lb',ub'):bs
      | otherwise = (min lb lb', max ub ub') : bs

runTask2 :: IO Int
runTask2 = runDay 11 task2

-------------
-- Testing --
-------------


-- >>> mergeIntervals [(423,423),(471,471),(448,448),(496,496),(415,415),(463,463),(456,456),(504,504),(430,430),(478,478),(441,441),(489,489),(422,422),(470,470),(449,449),(497,497),(412,412),(460,460),(459,459),(507,507),(433,433),(481,481),(438,438),(486,486),(424,424),(472,472),(447,447),(495,495),(416,416),(464,464),(455,455),(503,503),(429,429),(477,477),(442,442),(490,490),(421,421),(469,469),(450,450),(498,498)]
-- [(412,412),(415,416),(421,424),(429,430),(433,433),(438,438),(441,442),(447,450),(455,456),(459,460),(463,464),(469,472),(477,478),(481,481),(486,486),(489,490),(495,498),(503,504),(507,507)]

newtype Interval = Interval (Int,Int) deriving (Show, Eq, Ord)

uninterval :: Interval -> (Int, Int)
uninterval (Interval xs) = xs

instance Arbitrary Interval where
  arbitrary :: Gen Interval
  arbitrary = do
    x <- arbitrary
    y <- arbitrary `suchThat` (>= x)
    pure (Interval (x,y))

  shrink :: Interval -> [Interval]
  shrink (Interval xs)
    = xs
      |> shrink
      |> filter (\(x,y) -> x <= y)
      |> fmap Interval

intervalInvariant :: (Int,Int) -> Bool
intervalInvariant (lb,ub) = lb <= ub

prop_merge_preserves_invariant :: [Interval] -> Bool
prop_merge_preserves_invariant xs
  = xs
    |> map uninterval
    |> mergeIntervals
    |> all intervalInvariant

egInstrs :: Instrs
egInstrs = parseInput instrsP egInput

intervals :: [Int] -> [(Int,Int)]
intervals
  = sort
 .> foldr f []
  where
    f :: Int -> [(Int, Int)] -> [(Int, Int)]
    f x [] = [(x,x)]
    f x ((lb,ub):ys)
      | x + 1 == lb = (x,ub):ys
      | otherwise   = (x,x):(lb,ub):ys
