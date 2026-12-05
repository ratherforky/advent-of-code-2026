{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
module Day4 where

import AoCPrelude
import Data.Maybe (catMaybes, fromJust)

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set


import Queue (Queue)
import Queue qualified as Q

import Debug.Trace (traceShowId, traceShow)
import Data.List.NonEmpty (nonEmpty)

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
"""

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

barcodeCharP :: Parser (Maybe Colour)
barcodeCharP
  =  Nothing <$  char '?'
 <|> Just    <$> colourP

barcodeP :: Parser [Maybe Colour]
barcodeP = some barcodeCharP

barcodesP :: Parser [[Maybe Colour]]
barcodesP = everyLine barcodeP

-- >>> parseInput barcodesP egInput
-- [[Just R,Just G,Just B,Just R,Just G,Just B,Just R,Just G,Just B,Just R],[Nothing,Just R,Just V],[Just O,Nothing,Nothing,Just V,Nothing,Nothing,Nothing,Just Y],[Nothing,Nothing,Just B,Just G,Nothing,Just V,Nothing,Nothing],[Nothing,Nothing,Just B,Nothing,Nothing,Nothing,Nothing,Nothing],[Nothing,Nothing,Nothing]]

------------
-- Task 1 --
------------

validPrint :: [Maybe Colour] -> [Colour] -> Bool
validPrint barcode cs = and $ zipWith p (cycle cs) barcode
  where
    p :: Colour -> Maybe Colour -> Bool
    p _ Nothing   = True
    p c (Just c') = c == c'

-- >>> validPrint [R,G,B] (parseInput barcodeP "rgbrgbrgbr")
-- True
-- >>> validPrint [R,G] (parseInput barcodeP "rgbrgbrgbr")
-- False
-- >>> validPrint [O,V,Y,V,O] (parseInput barcodeP "o??v???y")
-- True
-- >>> validPrint [O,V,Y] (parseInput barcodeP "o??v???y")
-- False

findValidPrint :: [Maybe Colour] -> Int
findValidPrint barcode = case uniqueColours of
  [] -> 1
  _  -> uniqueColours
        |> Q.singleton
        |> breadthFirstPrints
        |> filter (validPrint barcode)
        |> head
        |> length
  where
    uniqueColours = barcode |> catMaybes |> nub

breadthFirstPrints :: Queue [Colour] -> [[Colour]]
breadthFirstPrints queue = case Q.dequeue queue of
  Nothing -> error "This should be infinite"
  Just (cs, queue')
    -> permutations cs
    ++ breadthFirstPrints (enqueueAll [ (c:cs) | c <- nub cs] queue')

enqueueAll :: [a] -> Queue a -> Queue a
enqueueAll xs queue = foldl' (flip Q.enqueue) queue xs


-- >>> task1 egInput
-- 16

task1 :: String -> Int
task1
  = parseInput barcodesP
 .> map findValidPrint
 .> sum

runTask1 :: IO Int
runTask1 = runDay 4 task1

------------
-- Task 2 --
------------


egInput2 :: String
egInput2 = """
rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
"""

findLowestMod :: Map Colour [Int] -> Int
findLowestMod m
  | Map.size m <= 1 = 1
  | otherwise = fromJust $ find (modValid m) [2..]

modValid :: Map Colour [Int] -> Int -> Bool
modValid mc n
  = mc
    |> Map.elems
    |> map (map (`mod` n) .> Set.fromList)
    |> (\sets -> sum (map Set.size sets) == Set.size (Set.unions sets))

-- >>> task2 egInput2
-- 16

task2 :: String -> Int
task2
  = filter (/= '\n')
 .> parseInput barcodeP
 .> (`zip` [0..])
 .> (>>= (\(maybeC, i) -> case maybeC of
              Nothing -> []
              Just c  -> [(c, [i])]
    ))
 .> Map.fromListWith (++)
 .> findLowestMod


runTask2 :: IO Int
runTask2 = runDay 4 task2


