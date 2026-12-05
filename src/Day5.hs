{-# language MultilineStrings, GeneralisedNewtypeDeriving #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
{-# LANGUAGE LambdaCase #-}
module Day5 where

import AoCPrelude

import Data.Set qualified as Set

import Test.QuickCheck
import Debug.Trace (traceShowId, traceShow)

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
[9] [*9] [/2] [1->9] [oct] [bksp]
"""

data Button
  = App UInt
  | Mul UInt
  | Div UInt
  | RW  UInt UInt
  | Oct
  | Bksp
  deriving (Show, Eq)

buttonP :: Parser Button
buttonP = char '[' *> buttonP' <* char ']'
  where
    buttonP' = choice
      [ Oct  <$  string "oct"
      , Bksp <$  string "bksp"
      , Mul  <$  char '*' <*> uint
      , Div  <$  char '/' <*> uint
      , RW   <$> uint <* string "->" <*> uint
      , App  <$> uint
      ]

buttonsP :: Parser [Button]
buttonsP = manyIgnoreWhitespace buttonP

-- >>> parseInput buttonsP egInput
-- [App 9,Mul 9,Div 2,RW 1 9,Oct,Bksp]

------------
-- Task 1 --
------------

-- Unsigned int: https://en.wikipedia.org/wiki/Word_(computer_architecture)
-- type UInt = Word -- In AoCPrelude

newtype Display = Display UInt
  deriving (Show, Eq, Ord, Arbitrary)

unDisplay :: Display -> UInt
unDisplay (Display n) = n

-- >>> toRevDigits (Display 134)
-- [4,3,1]
-- >>> toRevDigits (Display 0)
-- []

toRevDigits :: Display -> [UInt]
toRevDigits = toRevDigitsWithBase 10

toRevDigitsWithBase :: UInt -> Display -> [UInt]
toRevDigitsWithBase b (Display n) = go n
  where
    go n'
      | n' <= 0   = []
      | otherwise = n' `mod` b : go (n' `div` b)

-- >>> fromRevDigits [4,3,1]
-- Display 134
-- >>> fromRevDigits (toRevDigits (Display 253))
-- Display 253

fromRevDigits :: [UInt] -> Display
fromRevDigits = fromRevDigitsWithBase 10

fromRevDigitsWithBase :: UInt -> [UInt] -> Display
fromRevDigitsWithBase b
  = zipWith (\i d -> d * b ^ i) [0 :: UInt ..]
 .> sum
 .> Display

prop_digits_inv :: Display -> Property
prop_digits_inv x = fromRevDigits (toRevDigits x) === x

-- prop_digits_inv' :: [UInt] -> Property
-- prop_digits_inv' x
--   = x /= [0] ==> toRevDigits (fromRevDigits x) === x

-- >>> app 3 (Display 0)
-- Display 3
-- >>> app 3 (Display 3)
-- Display 33

appD :: UInt -> Display -> Display
appD d display = fromRevDigits (d : toRevDigits display)


mulD :: UInt -> Display -> Display
mulD d (Display n) = Display (n * d)

divD :: UInt -> Display -> Display
divD d (Display n) = Display (n `div` d)

-- >>> rewriteD 1 8 (Display 101)
-- Display 808

rewriteD :: UInt -> UInt -> Display -> Display
rewriteD x y
  = toRevDigits
 .> map (\d -> if d == x then y else d)
 -- Edge case where display is 0, which is represented as []
 .> (\case [] -> if x == 0 then [y] else []
           ds -> ds)
 .> fromRevDigits

-- >>> octD (Display 123)
-- Display 173

octD :: Display -> Display
octD
  = toRevDigitsWithBase 8
 .> fromRevDigitsWithBase 10

-- >>> bkspD (Display 26)
-- Display 2
-- >>> bkspD (Display 2)
-- Display 0
-- >>> bkspD (Display 0)
-- Display 0

bkspD :: Display -> Display
bkspD
  = toRevDigits
 .> drop 1
 .> fromRevDigits

pushButton :: Button -> Display -> Display
pushButton b = case b of
  App d   -> appD d
  Mul d   -> mulD d
  Div d   -> divD d
  RW  x y -> rewriteD x y
  Oct     -> octD
  Bksp    -> bkspD

-- >>> pushButtons (parseInput buttonsP "[9][*9][/2]") (Display 0)
-- Display 40

pushButtons :: Display -> [Button] -> Display
pushButtons display = foldl' (flip pushButton) display

buttonCombinations :: [Button] -> [[Button]]
buttonCombinations bs
  = [ [b] | b <- bs]
 ++ [ [b1,b2]
    | b1 <- bs
    , b2 <- bs
    ]
 ++ [ [b1,b2,b3]
    | b1 <- bs
    , b2 <- bs
    , b3 <- bs
    ]

-- >>> task1 egInput
-- 4268


task1 :: String -> UInt
task1
  = parseInput buttonsP
 .> buttonCombinations
 .> map (pushButtons (Display 0) .> unDisplay)
 .> Set.fromList
 .> sum

runTask1 :: IO UInt
runTask1 = runDay 5 task1

------------
-- Task 2 --
------------

-- >>> task2 egInput
-- 35332647

task2 :: String -> UInt
task2 str
  = dfs Set.empty (Display 0)
    |> Set.toList
    |> map unDisplay
    |> sum
  where
    buttons = parseInput buttonsP str

    dfs visited display
      = foldl' dfs visited'
          [ display'
          | b <- buttons
          , let display' = pushButton b display
          , display' < Display 10000
          , Set.notMember display' visited'
          ]
      where
        visited' = Set.insert display visited

runTask2 :: IO UInt
runTask2 = runDay 5 task2
