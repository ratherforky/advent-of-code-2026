module Main where

import Day3 (task1, task2)

main :: IO ()
main = readFile "src/inputs/Day3InputBig.txt" >>= (print . task2)
