{-# language MultilineStrings #-}
{-# LANGUAGE InstanceSigs, ImportQualifiedPost #-}
{-# LANGUAGE BangPatterns #-}
module Day3 where

import AoCPrelude

import Data.Set (Set)
import Data.Set qualified as Set
-- import Debug.Trace (traceShow, traceShowId)

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
#...#
.....
.....
.....
#...#
"""

data Cell = Empty | Tree deriving (Show, Eq, Ord)

cellP :: Parser Cell
cellP = Empty <$ char '.'
    <|> Tree  <$ char '#'

treeLineP :: Parser [Cell]
treeLineP = some cellP

newlineOrEndP :: Parser ()
newlineOrEndP = void (char '\n') <|> eof

forrestP :: Parser [[Cell]]
forrestP = some (treeLineP <* newlineOrEndP)

-- >>> parseMaybe forrestP egInput
-- Just [[Tree,Empty,Empty,Empty,Tree],[Empty,Empty,Empty,Empty,Empty],[Empty,Empty,Empty,Empty,Empty],[Empty,Empty,Empty,Empty,Empty],[Tree,Empty,Empty,Empty,Tree]]

--------------
-- Tree Set --
--------------

{-
We could represent tree locations using a Map/dictionary
from coordinates to `Cell`, i.e. whether there's a tree at the coordinate
or whether it's empty. This would be very similar to making an array of `Cell`s.
However, we can represent the exact same information much more efficiently by
storing a `Set` of coordinates instead. This is a 'sparse' representation vs a
'dense' representation.

`Set` also gives us access to a lot of efficient operations,
e.g. O(log n) for finding the minimum coordinate, O(log n) splitting the set
between coordinates before and after a particular coordinate, and of course
O(log n) for checking membership of the set. All of these operations are O(log n)
because `Set`s are size balanced binary trees under the hood.

-}

data Coord = Coord Int Int deriving (Show, Eq)

-- Custom Ord instance, row-major order.
-- Default `Ord` instance would be column-major.
-- Could work either way but row-major was nicer for me to reason about.
-- https://en.wikipedia.org/wiki/Row-_and_column-major_order
instance Ord Coord where
  (<=) :: Coord -> Coord -> Bool
  Coord x1 y1 <= Coord x2 y2
    = (y1 == y2 && x1 <= x2)
    || y1 < y2

buildTreeSet :: [[Cell]] -> Set Coord
buildTreeSet css = Set.fromList
  [ Coord x y
  | (y, cs) <- zip [0..] css
  , (x, c)  <- zip [0..] cs
  , c == Tree
  ]


------------------
-- Unified task --
------------------

{-
Rough sketch of the algorithm:
1. Find the smallest Coord in the Set. That's the top left corner of the square.
2. Find every possible top right corner of the square given that top left corner.
3. For each potential top right corner, you know exactly where each of the other
   corners should be (since you now have one side of the square and all sides are
   equal and at right angles). Check those positions for trees (O(log n) thanks to Set)
4. Add the number of possible squares for that top left corner to the running count
   and remove it from the Set.
5. Back to step 1 until there are no more Coords left.
6. Return running total of possible squares.

Very rough time complexity estimate (where `n` is the number of trees):
O(n^2 log n)

For task 1, since we can aggressively cut down the possible top right corners efficiently,
it might be more like O(n log^2 n)
-}
-- 

task :: (Int -> Int -> Set Coord -> Set Coord) -> String -> Int
task setSlimmingFunc
  = parseInput forrestP
 .> buildTreeSet
 .> go 0
  where
    -- Tail recursive function which will get optimised into a loop
    -- https://www.youtube.com/watch?v=_JtPhF8MshA
    go :: Int -> Set Coord -> Int
    go !squareCount xys = case Set.minView xys of
      Nothing -> squareCount -- Base case where no trees/Coords are left
      Just (Coord x y, xys') -> go (squareCount + numNewSquares) xys'
        where
          numNewSquares
            = xys'
              |> setSlimmingFunc x y
              |> Set.filter (\(Coord x' y') -> -- Check other 2 corners of the square
                    let dx = x' - x
                        dy = y' - y
                        leftCorner  = Coord (x  - dy) (y  + dx)
                        rightCorner = Coord (x' - dy) (y' + dx)
                    in all (`Set.member` xys') [leftCorner, rightCorner]
                  )
              |> Set.size


------------
-- Task 1 --
------------

runTask1 :: IO Int
runTask1 = runDay 3 task1

-- >>> task1 egInput3
-- 30

-- Top right corner must be on same line and to the right of the top left,
-- so state space can be cut significantly. `Set.split` lets us do the cutting
-- in O(log n) time.
task1 :: String -> Int
task1 = task (\_ y -> Set.split (Coord 0 (y + 1)) .> fst)


------------
-- Task 2 --
------------

runTask2 :: IO Int
runTask2 = runDay 3 task2

-- >>> task2 egInput196
-- 196

-- Can't do the same kind of cuttings as task1, but we still need to make sure
-- the top right corner is strictly to the right of the top left,
-- otherwise we'd get double counting.
task2 :: String -> Int
task2 = task (\x _ -> Set.filter (\(Coord x' _) -> x' > x))

------------------
-- Other inputs --
------------------

egInput2 :: String
egInput2 = """
#...#
.....
..#.#
.....
#.#.#
"""

egInput3 :: String
egInput3 = """
#####
#####
#####
#####
#####
"""

egInputs :: [String]
egInputs
  = ["""
#...#
.....
.....
.....
#...#
""","""
.#..#
.....
.....
.#..#
.....
""","""
.....
.....
.##..
.##..
.....
""","""
#.###
.##.#
##.##
.#.#.
.##.#
""","""
#..#
.##.
.##.
#..#
""","""
#...#
.....
..#.#
.....
#.#.#
""","""
#...#..
.......
..#...#
.......
#...#..
.......
..#...#
""","""
.##..
.##.#
.....
#.##.
..##.
""","""
#.#.#
.....
#.#.#
.....
#.#.#
""","""
#####
#####
#####
#####
#####
"""]

egInput196 :: String
egInput196 = """
#######
#######
#######
#######
#######
#######
#######
"""

-------------------
-- Misc. testing --
-------------------

egCoordSet :: Set Coord
egCoordSet
  = egInput2
    |> parseInput forrestP
    |> buildTreeSet

-- >>> egCoordSet
-- fromList [Coord 0 0,Coord 4 0,Coord 2 2,Coord 4 2,Coord 0 4,Coord 2 4,Coord 4 4]

-- >>> Set.split (Coord 2 2) egCoordSet
-- (fromList [Coord 0 0,Coord 4 0],fromList [Coord 4 2,Coord 0 4,Coord 2 4,Coord 4 4])

-- >>> map task1 egInputs
-- [1,1,1,1,2,2,2,2,5,30]
