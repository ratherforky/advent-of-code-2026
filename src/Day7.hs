{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
{-# LANGUAGE LambdaCase #-}
module Day7 where

import AoCPrelude
import Data.Char (isAlpha)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

import Linear ( V2(..), (*^) )
import Data.Maybe (mapMaybe, fromJust)
import Debug.Trace (traceShowId, traceShow)
import qualified Data.Set as Set


-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
"""

type LocationID = String

data LocationInstr
  = Absolute (V2 Int)
  | Relative (V2 Int) LocationID
  | Between LocationID LocationID
  deriving (Show, Eq, Ord)

locationIDP :: Parser LocationID
locationIDP = some (satisfy isAlpha)

plusMinusInt :: Parser Int
plusMinusInt
  =  tok "+" *> int
 <|> tok "-" *> (negate <$> int)

locationInstrP :: Parser LocationInstr
locationInstrP = choice
  [ Absolute <$ tok "is at" <*> (V2 <$> int <* tok "," <*> int)
  , Relative <$ tok "is"
             <*> (V2 <$> plusMinusInt <* tok "," <*> plusMinusInt)
             <* tok "from" <*> locationIDP
  , Between <$ tok "is between" <*> locationIDP <* tok "and" <*> locationIDP
  ]

inputLineP :: Parser (LocationID, LocationInstr)
inputLineP = (,) <$> locationIDP <*> locationInstrP

inputP :: Parser (Map LocationID LocationInstr)
inputP = Map.fromList <$> everyLine inputLineP


-- >>> parseMaybe inputP egInput
-- Just (fromList [("A",Absolute 10606 13707),("B",Relative 17 (-161) "A"),("C",Relative (-91) 60 "D"),("D",Between "E" "B"),("E",Absolute 10379 13888),("F",Absolute 9960 13817),("G",Relative 0 0 "H"),("SHOVEL",Between "F" "C")])

inputP' :: Parser (Map LocationID [LocationInstr])
inputP'
  = everyLine inputLineP
    |> fmap (   map (\(x,y) -> (x,[y]))
             .> Map.fromListWith (++)
             .> fmap sort) 


------------
-- Task 1 --
------------

-- >>> task1 egInput
-- V2 10185 13797


task1 :: String -> V2 Int
task1 str = eval (parseInput inputP str) "SHOVEL"

eval :: Map LocationID LocationInstr -> LocationID -> V2 Int
eval m = go
  where
    go locID = case m Map.! locID of
      Absolute pos -> pos
      Relative dPos locID' -> go locID' + dPos
      Between locID1 locID2 -> fmap (`div` 2) (go locID1 + go locID2)

runTask1 :: IO (V2 Int)
runTask1 = runDay 7 task1

------------
-- Task 2 --
------------

-- >>> task2 egInput

task2 :: String -> V2 Int
task2 str = eval' (parseInput inputP' str) "X"

-- runTask2 :: IO (V2 Int)
runTask2 = runDay 7 task2 -- (parseInput inputP' .> reverseMap ) -- .> (Map.!? "X"))

-- >>> egInput |> parseInput inputP |> reverseMap
-- fromList [("A",Relative (V2 (-17) 161) "B"),("D",Relative (V2 91 (-60)) "C"),("H",Relative (V2 0 0) "G")]

getLocationIDs :: LocationInstr -> [LocationID]
getLocationIDs = \case
  Relative _ loc   -> [loc]
  Between loc loc' -> [loc, loc']
  _                -> []

getLocationIDs' :: LocationInstrRev -> [LocationID]
getLocationIDs' = \case
  RelativeRev _ loc   -> [loc]
  BetweenRev loc loc' -> [loc, loc']

uniqueLocIDs :: Map LocationID LocationInstr -> [LocationID]
uniqueLocIDs
  = fmap getLocationIDs
 .> Map.toList
--  .> concatMap (uncurry (:))
 .> concatMap snd
 .> nub

data LocationInstrRev
  = RelativeRev (V2 Int) LocationID
  | BetweenRev LocationID LocationID
  deriving Show

reverseMap :: Map LocationID [LocationInstr] -> Map LocationID [LocationInstrRev]
reverseMap
  = Map.toList
 .> concatMap (\(loc, instrs)
                      -> [(loc', [RelativeRev dXY loc])
                         | Relative dXY loc' <- instrs
                         ] ++
                         concat
                           [ [ (locY, [BetweenRev loc locZ])
                             , (locZ, [BetweenRev loc locY])
                             ]
                           | Between locY locZ <- instrs
                           ]
             )
 .> Map.fromListWith (++)

eval' :: Map LocationID [LocationInstr] -> LocationID -> V2 Int
eval' m = go Set.empty
  where
    revM = reverseMap m

    go seenSet locID
      = let seenSet' = Set.insert locID seenSet
        in case m Map.!? locID of
             Just instrs | instrs |> filter (getLocationIDs .> all (`Set.notMember` seenSet)) |> notNull
               -> instrs
                  |> traceShow ("fwd: " ++ locID)
                  |> filter (getLocationIDs .> all (`Set.notMember` seenSet))
                  |> traceShowId
                  |> map (\case Absolute pos -> Just pos
                                Relative dPos locID' -> Just (go seenSet' locID' + dPos)
                                Between locID1 locID2
                                  -> Just (fmap (`div` 2)
                                                (go seenSet' locID1 + go seenSet' locID2)))
                  |> traceShowId
                  |> choice
                  |> fromJust

             _ -> traceShow ("try bwd: " ++ locID) $ case revM Map.!? locID of
               Just instrs
                 -> instrs
                    |> traceShow ("bwd: " ++ locID)
                    |> filter (getLocationIDs' .> all (`Set.notMember` seenSet))
                    |> traceShowId
                    |> map (\case RelativeRev dPos locID' -> Just (go seenSet' locID' + negate dPos)
                                  BetweenRev locID1 locID2
                                    -> Just (2 *^ go seenSet' locID1 - go seenSet' locID2))
                    |> traceShowId
                    |> choice
                    |> fromJust
               _ -> error ("locID: " ++ locID)

