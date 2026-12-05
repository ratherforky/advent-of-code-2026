{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
module DayTemplate where

import AoCPrelude

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """

"""


------------
-- Task 1 --
------------

-- >>> task1 egInput


task1 :: String -> Int
task1
  = error "todo"

runTask1 :: IO Int
runTask1 = runDay (error "add day number") task1

------------
-- Task 2 --
------------

-- >>> task2 egInput

task2 :: String -> Int
task2
  = error "todo"

runTask2 :: IO Int
runTask2 = runDay (error "add day number") task2
