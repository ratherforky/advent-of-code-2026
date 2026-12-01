{-# language MultilineStrings, TypeApplications #-}
module Day1 where

import Data.List (sort, group, sortOn)

-- import AoCPrelude

infixl 9 .>
(.>) :: (a -> b) -> (b -> c) -> a -> c
(.>) = flip (.)

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
"""


------------
-- Task 1 --
------------

runTask1 :: IO Int
runTask1 = task1 <$> readFile "src/inputs/Day1Input.txt"
-- runTask1 = runDay 1 task1


-- >>> task1 egInput
-- 186276


task1Original :: String -> Int
task1Original
  = lines
 .> map (read :: String -> Int)
--  .> map (read @Int) -- Alternatively, using TypeApplications language extension
 .> sort
 .> group
 .> sortOn (length .> negate)
 .> take 3
 .> map head
 .> product

readInt :: String -> Int
readInt = read



task :: ([Int] -> Int) -> String -> Int
task sortOnFunc
  = lines
 .> map (read :: String -> Int)
--  .> map (read @Int) -- Alternatively, using TypeApplications language extension
 .> sort
 .> group
 .> sortOn sortOnFunc
 .> take 3
 .> map head
 .> product

task1 :: String -> Int
task1 = task (length .> negate)

------------
-- Task 2 --
------------

runTask2 :: IO Int
runTask2 = task2 <$> readFile "src/inputs/Day1Input.txt"
-- runTask2 = runDay 1 task2

-- >>> task2 egInput
-- 193050

task2 :: String -> Int
task2 = task length


