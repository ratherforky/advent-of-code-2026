{-# language MultilineStrings #-}
{-# language ImportQualifiedPost #-}
{-# language PartialTypeSignatures #-}
{-# LANGUAGE TupleSections #-}
{-# language TemplateHaskell, TypeFamilies #-}
{-# language FlexibleInstances, MultiParamTypeClasses #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ScopedTypeVariables #-}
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
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Tuple.Extra (both)
import System.Random (randomRIO)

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
    g = graphFromStr str

graphFromStr :: String -> UGr
graphFromStr = parseInput inputP .> makeGraph

runTask1 :: IO Int
runTask1 = runDay 6 task1

------------
-- Task 2 --
------------

{-
Definitely overkill, but I thought it'd be fun to solve this one with
a physics simulation.
-}

data Vertex = Vertex Int deriving Show
instance Component Vertex where type Storage Vertex = Map Vertex

-- data Edge = Edge Entity Entity
-- instance Component Edge where type Storage Edge = Map Edge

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

newtype Graph = Graph UGr deriving Show
instance Component Graph where type Storage Graph = Unique Graph

newtype VertexEntityMap = VertexEntityMap (IntMap Entity) deriving Show
instance Component VertexEntityMap where
  type Storage VertexEntityMap = Unique VertexEntityMap



makeWorld "World"
  [ ''Camera
  , ''Vertex -- , ''Edge
  , ''Position, ''Velocity, ''Force, ''Movable
  , ''SpringConstant
  , ''Graph, ''VertexEntityMap
  ]

type System' a = System World a

-- >>> task2 egInput

task2 :: String -> Int
task2
  = error "todo"

display :: Display
display = InWindow "AoC Day 6" (1024, 1024) (10, 10)


initialise :: [(Int, Position)] -> UGr -> System' ()
initialise fixedVertices g = do
  set global ( Camera 0 20 )
  set global ( SpringConstant 0.1 )

  vertexEntityList <- for (Graph.nodes g) $ \vertex -> do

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

  newEntity_ (Graph g, VertexEntityMap (IntMap.fromList vertexEntityList))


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
  liftIO (putStrLn "step")
  resetForces
  -- edgeForces
  -- secondOrder
  repulsion
  updateVelocities dt
  stepPosition dt
  inextensibleEdges

resetForces :: System' ()
resetForces = cmap (\(Force _) -> Force 0)

-- edgeRepel :: System' ()
-- edgeRepel = do
--   cmapM_ $ \(Edge src dst) -> do
--     Position srcPos <- get src
--     Position dstPos <- get dst
--     let diffVec = dstPos - srcPos
--         dfv
--           | diffVec <= 0.01 = 1
--           | otherwise = signorm diffVec

--     -- liftIO $ print dfv
--     modify src $ \(Force fv) -> Force (fv - dfv)
--     modify dst $ \(Force fv) -> Force (fv + dfv)

repulsion :: System' ()
repulsion = do
  cmapM_ $ \(Vertex v, Position p, srcE :: Entity) -> do
    cmapM_ $ \(Vertex v', Position p') -> do
      if v == v' then
        pure ()
      else do
        randDir <- liftIO $ do
          x <- randomRIO (0,1)
          y <- randomRIO (0,1)
          pure (V2 x y)

        let diffVec = p' - p
            dfv
              | diffVec <= 0.0001 = 0.01 *^ randDir
              | otherwise = 0.5 * (1 / ((norm diffVec) ^ (2 :: Int))) *^ signorm diffVec

        modify srcE $ \(Force fv) -> Force (fv - dfv)




edgeForces :: System' ()
edgeForces = do
  SpringConstant k <- get global

  cmapM_ $ \(Graph g, VertexEntityMap ve) -> do
    for_ (Graph.edges g) $ \(src, dst) -> do
      let srcE = ve IntMap.! src
          dstE = ve IntMap.! dst

      Position srcPos <- get srcE
      Position dstPos <- get dstE

      let diffVec = dstPos - srcPos
          dfv
            | diffVec <= 0.001 = k *^ 1
            | otherwise = k *^ (diffVec - signorm diffVec)

      liftIO $ print dfv
      modify srcE $ \(Force fv) -> Force (fv + dfv)
      modify dstE $ \(Force fv) -> Force (fv - dfv)


secondOrder :: System' ()
secondOrder = do
  cmapM_ $ \(Graph g, VertexEntityMap ve) -> do
    cmapM_ $ \(Vertex vertex, Velocity srcPos) -> do
      let secondOrderNeighbours
            = Graph.neighbors g vertex
              |> concatMap (Graph.neighbors g)
              |> map (ve IntMap.!)

      let srcE = ve IntMap.! vertex
      for_ secondOrderNeighbours $ \dstE -> do
        Position dstPos <- get dstE

        let diffVec = dstPos - srcPos
            dfv
              | diffVec <= 0.001 = 0.05 *^ 1
              | otherwise = 0.05 *^ (diffVec - signorm diffVec)

        modify srcE $ \(Force fv) -> Force (fv + dfv)



updateVelocities :: Float -> System' ()
updateVelocities dt = do
  -- F = m a
  let mass = 5
  cmap $ \(Vertex _, Velocity v, Force fv)
          -> Velocity $ v + (dt *^ (fv / mass))

inextensibleEdges :: System' ()
inextensibleEdges = do
  cmapM_ $ \(Graph g, VertexEntityMap ve) -> do
    for_ (Graph.edges g) $ \(src, dst) -> do
      let srcE = ve IntMap.! src
          dstE = ve IntMap.! dst

      (Position srcPos, Movable srcMovable) <- get srcE
      (Position dstPos, Movable dstMovable) <- get dstE

      let diffVec = dstPos - srcPos

      if diffVec >= 0.01 && norm diffVec > 1 then do
        liftIO $ print diffVec
        if | not srcMovable -> set dstE (Position $ srcPos + signorm diffVec) -- set srcE (Position $ dstPos - signorm diffVec)
           | not dstMovable -> set srcE (Position $ dstPos - signorm diffVec) -- set dstE (Position $ srcPos + signorm diffVec)
           | srcMovable && dstMovable -> set dstE (Position $ srcPos + signorm diffVec)
           | otherwise  -> set dstE (Position $ srcPos + signorm diffVec) -- liftIO $ putStrLn "Two unmovable vertexes directly connected"
      else do
        liftIO $ putStrLn "ignoring"
        pure ()

stepPosition :: Float -> System' ()
stepPosition dt
  = cmap $ \(Velocity v, Position p) -> Position (p + dt *^ v)


runTask2 :: IO ()
runTask2 = do --runDay (error "add day number") task2
  w <- initWorld
  let g = graphFromStr egInput
  runWith w $ do
    initialise
      [ (1, Position (V2 11 20))
      , (2, Position (V2 10 22))
      , (3, Position (V2 12 20))
      ]
      g
    -- cdebug (\(Boid, Velocity v) -> v)
    play display
         black
         60
         draw
         (\_ -> pure ())
         step

