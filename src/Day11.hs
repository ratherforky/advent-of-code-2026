{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
module Day11 where

import AoCPrelude
import Debug.Trace (traceShowId)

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
task1
  = parseInput instrsP
 .> traceShowId
 .> foldl' f 2026
 where
  f :: Int -> Instr -> Int
  f acc (Instr (Add x) NoGuard) = acc + x
  f acc (Instr (SubFrom x) NoGuard) = x - acc
  f acc (Instr (Add x) (Guard LT' y))
    = if acc < y then acc + x else acc
  f acc (Instr (Add x) (Guard GT' y))
    = if acc > y then acc + x else acc
  f acc (Instr (SubFrom x) (Guard LT' y))
    = if acc < y then x - acc else acc
  f acc (Instr (SubFrom x) (Guard GT' y))
    = if acc > y then x - acc else acc


runTask1 :: IO Int
runTask1 = runDay 11 task1

-- >>> runTask1
-- 723411082

------------
-- Task 2 --
------------

-- >>> task2 egInput

task2 :: String -> Int
task2
  = error "todo"

runTask2 :: IO Int
runTask2 = runDay (error "add day number") task2
