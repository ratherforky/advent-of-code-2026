{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
{-# LANGUAGE BangPatterns #-}
module Day11 where

import AoCPrelude
import Debug.Trace (traceShowId, traceShow)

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
    f acc i@(Instr op cond)
      | condHolds acc cond = traceShow i $ traceShowId $ applyOp acc op
      | otherwise = traceShow i $ traceShowId $ acc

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

egInstrs :: Instrs
egInstrs = parseInput instrsP egInput

-- >>> task2 egInput
-- [423,471,448,496,415,463,456,504,430,478,441,489,422,470,449,497,412,460,459,507,433,481,438,486,424,472,447,495,416,464,455,503,429,477,442,490,421,469,450,498]

-- >>> applyInstrs 410 egInstrs
-- 2028

-- List as non-determinism monad
foo :: [Int] -> [Instr] -> [Int]
foo !accs []  = accs
foo !accs (i@(Instr op cond) : xs)
  -- = traceShow i $ traceShow (length accs) $ traceShow (length $ nub accs) $ flip foo xs $ do
  = traceShow i $ traceShow (length accs) $
    traceShow (intervals accs) $ flip foo xs $ do
      acc <- accs
      let accRev = applyRevOp acc op
      case cond of
        NoGuard     -> [accRev]
        Guard LT' y -> concat [ [accRev | accRev < y]
                              , [acc    | acc   >= y]
                              ]
        Guard GT' y -> concat [ [accRev | accRev > y]
                              , [acc    | acc   <= y]
                              ]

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

-- >>> intervals [1,2,3,5,7,8,10]
-- [(1,3),(5,5),(7,8),(10,10)]

-- foo :: Int -> [Instr] -> [Int]
-- foo acc [] = [acc]
-- foo acc (i@(Instr op cond) : xs) = traceShow i $ traceShow acc $ do
--   let accRev = applyRevOp acc op
--   acc' <- case cond of
--             NoGuard     -> [accRev]
--             Guard LT' y -> concat [ [accRev | accRev < y]
--                                   , [acc    | acc   >= y]
--                                   ]
--             Guard GT' y -> concat [ [accRev | accRev > y]
--                                   , [acc    | acc   <= y]
--                                   ]
--   foo acc' xs

applyRevOp :: Int -> InstrType -> Int
applyRevOp acc op = case op of
  SubFrom x -> x - acc
  Add x -> acc - x

task2 :: String -> Int -- Int
task2 str
  = reverse instrs
    |> foo [2026]
    -- |> foo 2026
    -- |> filter (\x -> applyInstrs x instrs == 2026)
    -- |> nub
    -- |> sort
    |> length
  where
    instrs = parseInput instrsP str


-- runTask2 :: IO [Int]
-- runTask2 :: IO Int
runTask2 :: IO Int
runTask2 = runDay 11 task2

-- ghci> applyInstrs 412 egInstrs
-- Instr (Add 48) (Guard LT' 460)
-- 460  503
-- Instr (SubFrom 1538) NoGuard
-- 1078 1035
-- Instr (SubFrom 2109) (Guard GT' 1055)
-- 1031 1035
-- Instr (Add 513) NoGuard
-- 1544 1548
-- Instr (Add (-8)) (Guard GT' 1554)
-- 1544 1548
-- Instr (SubFrom 3937) NoGuard
-- 2393 2389
-- Instr (SubFrom 4773) (Guard GT' 2385)
-- 2380 2384
-- Instr (Add 1) (Guard GT' 2380)
-- 2380 2385
-- Instr (SubFrom 4765) (Guard LT' 2382)
-- 2385 2385
-- Instr (Add (-1)) (Guard LT' 2384)
-- 2385 2385
-- Instr (SubFrom 4769) (Guard LT' 2385)
-- 2385 2385
-- Instr (Add (-359)) NoGuard
-- 2026 2026
