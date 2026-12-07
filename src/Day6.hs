{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
{-# LANGUAGE TupleSections #-}
{-# language TemplateHaskell, TypeFamilies #-}
{-# language FlexibleInstances, MultiParamTypeClasses #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiWayIf #-}
module Day6 where

import AoCPrelude

import Data.Graph.Inductive ( UGr, Node )
import Data.Graph.Inductive qualified as Graph

-- For Task 2

import Apecs
import Apecs.Physics.Gloss
import Apecs.Gloss

import Linear ( (*^), V2(..), norm, signorm )
import Data.Traversable (for)
import Witch
import Data.Foldable (for_)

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
    nodes = connections >>= (uncurry (:)) |> nub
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

{-
Definitely overkill, but I thought it'd be fun to solve this one with
a physics simulation.
-}

newtype Vertex = Vertex Int deriving Show
instance Component Vertex where type Storage Vertex = Map Vertex

data Edge = Edge Entity Entity
instance Component Edge where type Storage Edge = Map Edge

newtype Position = Position (V2 Float) deriving Show
instance Component Position where type Storage Position = Map Position

newtype Velocity = Velocity (V2 Float) deriving Show
instance Component Velocity where type Storage Velocity = Map Velocity

newtype Force = Force (V2 Float) deriving Show
instance Component Force where type Storage Force = Map Force

newtype Movable = Movable Bool deriving Show
instance Component Movable where type Storage Movable = Map Movable

newtype SpringConstant = SpringConstant Float deriving (Show, Eq, Num)
instance Component SpringConstant where
  type Storage SpringConstant = Global SpringConstant
instance Semigroup SpringConstant where
  (<>) :: SpringConstant -> SpringConstant -> SpringConstant
  (<>) = (+)
instance Monoid SpringConstant where
  mempty :: SpringConstant
  mempty = 0

makeWorld "World"
  [ ''Camera
  , ''Vertex, ''Edge
  , ''Position, ''Velocity, ''Force, ''Movable
  , ''SpringConstant
  ]

type System' a = System World a

-- >>> task2 egInput

task2 :: String -> Int
task2
  = error "todo"

display :: Display
display = InWindow "AoC Day 6" (1024, 1024) (10, 10)


initialise :: [(Int, Position)] -> [(Int, [Int])] -> System' ()
initialise fixedVertices connections = do
  set global ( Camera 0 20 )
  set global ( SpringConstant 0.1 )

  vertexEntityMap <- for vertexes $ \vertex -> do

    entID <- case lookup vertex fixedVertices of
      Just pos -> newEntity (Vertex vertex, pos, Movable False)
      Nothing  -> newEntity
                    ( Vertex vertex
                    , Position 0 -- (V2 10 20)-- (V2 (unsafeFrom vertex) (unsafeFrom vertex))
                    , Velocity 0
                    , Force 0
                    , Movable True
                    )

    pure (vertex, entID)

  for_ edges $ \(src, dst) -> do
    maybe (error "Entity lookup failed") newEntity_ $ do
      srcID <- lookup src vertexEntityMap
      dstID <- lookup dst vertexEntityMap
      Just (Edge srcID dstID)

  pure ()
  where
    vertexes = connections >>= (uncurry (:)) |> nub
    edges = connections >>= (\(x,xs) -> map (x,) xs)

draw :: System' Picture
draw = do
  vertexes <- foldDraw $ \(Vertex vertex, Position p) ->
                  let label = Text (show vertex)
                              |> scale 0.01 0.01
                  in translate' p $ color white $ (label <> circle 0.5)

  pure $ vertexes

translate' :: V2 Float -> Picture -> Picture
translate' (V2 x y) = translate x y

step :: Float -> System' ()
step dt = do
  resetForces
  edgeRepel
  updateVelocities dt
  stepPosition dt
  inextensibleEdge

resetForces :: System' ()
resetForces = cmap (\(Force _) -> Force 0)

edgeRepel :: System' ()
edgeRepel = do
  cmapM_ $ \(Edge src dst) -> do
    Position srcPos <- get src
    Position dstPos <- get dst
    let diffVec = dstPos - srcPos
        dfv
          | diffVec <= 0.01 = 1
          | otherwise = signorm diffVec

    -- liftIO $ print dfv
    modify src $ \(Force fv) -> Force (fv - dfv)
    modify dst $ \(Force fv) -> Force (fv + dfv)


-- edgeForces :: System' ()
-- edgeForces = do
--   SpringConstant k <- get global
--   cmapM_ $ \(Edge src dst) -> do
--     (Position srcPos) <- get src
--     (Position dstPos) <- get dst
--     let diffVec = dstPos - srcPos
--         dfv
--           | diffVec <= 0.01 = k *^ 1
--           | otherwise = k *^ (diffVec - signorm diffVec)
    
--     liftIO $ print dfv
--     modify src $ \(Force fv) -> Force (fv + dfv)
--     modify dst $ \(Force fv) -> Force (fv - dfv)

updateVelocities :: Float -> System' ()
updateVelocities dt = do
  -- F = m a
  let mass = 5
  cmap $ \(Vertex _, Velocity v, Force fv)
          -> Velocity $ v + (dt *^ (fv / mass))

inextensibleEdge :: System' ()
inextensibleEdge = cmapM_ $ \(Edge src dst) -> do
  (Position srcPos, Movable srcMovable) <- get src
  (Position dstPos, Movable dstMovable) <- get dst
  let diffVec = dstPos - srcPos
      unitDiffVec
        | diffVec <= 0.01 = 1
        | otherwise = signorm diffVec


  if norm diffVec > 1 then do
    if | dstMovable -> set dst (Position $ srcPos + unitDiffVec)
       | srcMovable -> set src (Position $ dstPos - unitDiffVec)
       | otherwise  -> liftIO $ putStrLn "Two unmovable vertexes directly connected"
  else do
    pure ()

stepPosition :: Float -> System' ()
stepPosition dt
  = cmap $ \(Velocity v, Position p) -> Position (p + dt *^ v)


runTask2 :: IO ()
runTask2 = do --runDay (error "add day number") task2
  w <- initWorld
  let connections = parseInput inputP egInput
  runWith w $ do
    initialise
      [ (1, Position (V2 11 20))
      , (2, Position (V2 10 22))
      , (3, Position (V2 12 20))
      ]
      connections
    -- cdebug (\(Boid, Velocity v) -> v)
    play display
         black
         60
         draw
         (\_ -> pure ())
         step

