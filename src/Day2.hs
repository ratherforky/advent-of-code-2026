{-# language MultilineStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TupleSections #-}
module Day2 where

import AoCPrelude

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput1, egInput2, egInput3 :: String
egInput1 = "roygbv"
egInput2 = "vbgyor"
egInput3 = "vvvvvv"

data Colour = R | O | Y | G | B | V deriving (Show, Eq, Ord, Enum)

colourP :: Parser Colour
colourP = choice
  [ R <$ char 'r'
  , O <$ char 'o'
  , Y <$ char 'y'
  , G <$ char 'g'
  , B <$ char 'b'
  , V <$ char 'v'
  ]

inputP :: Parser [Colour]
inputP = many colourP <* whitespace

-- >>> parseInput inputP "vbgyor"
-- [V,B,G,Y,O,R]

------------
-- Task 1 --
------------

runTask1 :: IO Int
runTask1 = runDay 2 task1

-- >>> map task1 [egInput1, egInput2, egInput3]
-- [11,30,35]

task1 :: String -> Int
task1
  = parseInput inputP
 .> calcInstrDist

calcInstrDist :: [Colour] -> Int
calcInstrDist
  = foldl' f (0, tail (cycle [R .. V]))
 .> fst
  where
    f :: (Int, [Colour]) -> Colour -> (Int, [Colour])
    f (!d, w:ws) t
      | w == t    = (d + 1, ws)
      | otherwise = f (d + 1, ws) t


------------
-- Task 2 --
------------

runTask2 :: IO Int
runTask2 = runDay 2 task2

-- >>> task2 "rybryb"
-- 32
-- >>> task2 "vrvbvg"
-- 33
-- >>> task2 "groovyyoyo"
-- 55
-- >>> task2 "roygbvroygbvroygbv"
-- 103

task2 :: String -> Int
task2
  = parseInput inputP
 .> reorderInstrs
 .> calcInstrDist

-- >>> reorderInstrs $ parseInput inputP "rybryb"
-- [R,R,B,B,Y,Y]
-- >>> reorderInstrs $ parseInput inputP "vrvbvg"
-- [R,V,V,V,B,G]
-- >>> reorderInstrs $ parseInput inputP "groovyyoyo"
-- [R,V,G,Y,Y,Y,O,O,O,O]
-- >>> reorderInstrs $ parseInput inputP "roygbvroygbvroygbv"
-- [R,R,R,V,V,V,B,B,B,G,G,G,Y,Y,Y,O,O,O]

reorderInstrs :: [Colour] -> [Colour]
reorderInstrs instrs = unfoldr f (R, buildInstrMap instrs)
  where
    f :: (Colour, Map Colour Int) -> Maybe (Colour, (Colour, Map Colour Int))
    f (src, instrMap) = do
      dst <- furthestInstr src instrMap
      Just (dst, (dst, spendInstr dst instrMap))

spendInstr :: Colour -> Map Colour Int -> Map Colour Int
spendInstr = Map.update f
  where
    f x | x <= 1    = Nothing
        | otherwise = Just (x - 1)

dist :: Colour -> Colour -> Int
dist src dst
  | src == dst = 6
  | otherwise  = (fromEnum dst - fromEnum src) `mod` 6

move :: Colour -> Int -> Colour
move src d = toEnum ((fromEnum src + d) `mod` 6)

buildInstrMap :: [Colour] -> Map Colour Int
buildInstrMap
  = map (, 1)
 .> Map.fromListWith (+)

furthestInstr :: Colour -> Map Colour Int -> Maybe Colour
furthestInstr src
  = Map.keys
 .> maximumOnMaybe (dist src)


-- Shortcut/hack for task 2, only valid if at least one of each colour present
-- See `aoc-day2-task2-shortcut.jpg` for an idea of the calculation
task2Shortcut :: String -> Int
task2Shortcut str = 6 * length (parseInput inputP str) - 5

-- Correct:
-- >>> task2Shortcut "roygbvroygbvroygbv"
-- 103

-- Wrong:
-- >>> task2Shortcut "rybryb"
-- 31
-- >>> task2 "rybryb"
-- 32
