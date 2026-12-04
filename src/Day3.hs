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

data Cell = Empty | Tree deriving (Show, Eq, Ord)

cellP :: Parser Cell
cellP = Empty <$ char '.'
    <|> Tree  <$ char '#'

treeLineP :: Parser [Cell]
treeLineP = some cellP

forrestP :: Parser [[Cell]]
forrestP = some (treeLineP <* newlineOrEndP)

newlineOrEndP :: Parser ()
newlineOrEndP = void (char '\n') <|> eof

-- >>> parseMaybe forrestP egInput
-- Just [[Tree,Empty,Empty,Empty,Tree],[Empty,Empty,Empty,Empty,Empty],[Empty,Empty,Empty,Empty,Empty],[Empty,Empty,Empty,Empty,Empty],[Tree,Empty,Empty,Empty,Tree]]
-- >>> parseMaybe forrestP egInput3
-- Just [[Tree,Tree,Tree,Tree,Tree],[Tree,Tree,Tree,Tree,Tree],[Tree,Tree,Tree,Tree,Tree],[Tree,Tree,Tree,Tree,Tree],[Tree,Tree,Tree,Tree,Tree]]


------------
-- Task 1 --
------------

runTask1 :: IO Int
runTask1 = runDay 3 task1

-- >>> task1 egInput

data Coord = Coord Int Int deriving (Show, Eq)

-- Custom Ord instance
instance Ord Coord where
  (<=) :: Coord -> Coord -> Bool
  Coord x1 y1 <= Coord x2 y2
    = (y1 == y2 && x1 <= x2)
    || y1 < y2

{-

Grid with coordinates:

-------------
|0,0|1,0|2,0|
-------------
|0,1|1,1|2,1|
-------------
|0,2|1,2|2,2|
-------------


Coord ordering:

-------------
| 1 | 2 | 3 |
-------------
| 4 | 5 | 6 |
-------------
| 7 | 8 | 9 |
-------------

Default/`(Int,Int)` ordering:

-------------
| 1 | 4 | 7 |
-------------
| 2 | 5 | 8 |
-------------
| 3 | 6 | 9 |
-------------

-}


-- Difference from tuple Ord instance:
-- >>> (2,2) <= (3,1)
-- True
-- >>> Coord 2 2 <= Coord 3 1
-- False

buildTreeMap :: [[Cell]] -> Set Coord
buildTreeMap css = Set.fromList
  [ Coord x y
  | (y, cs) <- zip [0..] css
  , (x, c)  <- zip [0..] cs
  , c == Tree
  ]

egCoordSet :: Set Coord
egCoordSet
  = egInput2
    |> parseInput forrestP
    |> buildTreeMap

-- >>> egCoordSet
-- fromList [Coord 0 0,Coord 4 0,Coord 2 2,Coord 4 2,Coord 0 4,Coord 2 4,Coord 4 4]

-- >>> Set.split (Coord 2 2) egCoordSet
-- (fromList [Coord 0 0,Coord 4 0],fromList [Coord 4 2,Coord 0 4,Coord 2 4,Coord 4 4])

-- >>> map task1 egInputs
-- [1,1,1,1,2,2,2,2,5,30]

-- >>> task1 egInput3
-- 30

task1 :: String -> Int
task1
  = parseInput forrestP
 .> buildTreeMap
 .> go 0
  where
    go :: Int -> Set Coord -> Int
    go !squareCount xys = case Set.minView xys of
      Nothing -> squareCount
      Just (Coord x y, xys') -> go (squareCount + numNewSquares) xys'
        where
          (coordsWithSameY, _) = Set.split (Coord 0 (y + 1)) xys'
          numNewSquares
            = coordsWithSameY
              |> Set.filter (\(Coord x' _) -> -- Check other 2 corners of the square
                    let y' = y + (x' - x)
                    in all (`Set.member` xys') [Coord x y', Coord x' y']
                  )
              |> Set.size

------------
-- Task 2 --
------------

runTask2 :: IO Int
runTask2 = runDay 3 task2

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

-- >>> task2 egInput196
-- 196

task2 :: String -> Int
task2
  = parseInput forrestP
 .> buildTreeMap
 .> go 0
  where
    go :: Int -> Set Coord -> Int
    go !squareCount xys = case Set.minView xys of
      Nothing -> squareCount
      Just (Coord x y, xys') -> go (squareCount + numNewSquares) xys'
        where
          numNewSquares
            = xys'
              |> Set.filter (\(Coord x' y') -> -- Check other 2 corners of the square
                    let dx = x' - x
                        dy = y' - y
                        leftCorner  = Coord (x  - dy) (y  + dx)
                        rightCorner = Coord (x' - dy) (y' + dx)
                    in x' > x
                       && all (`Set.member` xys') [leftCorner, rightCorner]
                  )
              |> Set.size


