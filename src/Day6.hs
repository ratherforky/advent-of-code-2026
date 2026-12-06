{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
{-# LANGUAGE TupleSections #-}
module Day6 where

import AoCPrelude

import Data.Graph.Inductive ( UGr, Node )
import Data.Graph.Inductive qualified as Graph

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
"""

inputLineP :: Parser (Int, [Int])
inputLineP
  = (,) <$> int <* char '-'
        <*> delim int "," newlineOrEndP

inputP :: Parser [(Int, [Int])]
inputP = some inputLineP

-- >>> parseInput inputP egInput
-- [(7,[8]),(6,[9,8]),(1,[4,6]),(5,[7,6,2]),(9,[2,4]),(3,[1]),(8,[3])]

makeGraph :: [(Int, [Int])] -> UGr
makeGraph connections
  = Graph.mkUGraph nodes edges
    |> Graph.undir
  where
    nodes = connections >>= (uncurry (:)) 
    edges = connections >>= (\(x,xs) -> map (x,) xs)



------------
-- Task 1 --
------------

-- >>> task1 egInput
-- 6


task1 :: String -> Node
task1 str
  = Graph.nodes g
    |> minimumOn (\v -> Graph.level v g |> map snd |> sum)
  where
    g = str
        |> parseInput inputP
        |> makeGraph


runTask1 :: IO Int
runTask1 = runDay 6 task1

------------
-- Task 2 --
------------


-- >>> task2 egInput

task2 :: String -> Int
task2
  = error "todo"

runTask2 :: IO Int
runTask2 = runDay (error "add day number") task2
