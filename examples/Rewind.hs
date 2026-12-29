{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Main (main) where

import Apecs
import Apecs.Experimental.Snapshot (snapshotWorld)
import Apecs.Gloss
import Control.Monad (guard)
import Data.Foldable (for_)
import Data.Maybe (listToMaybe)
import GHC.Generics (Generic)
import Linear (V2 (..), angle, distance, dot, lerp, norm, normalize, perp, project, quadrance, unangle, (*^))
import System.Exit (exitSuccess)
import System.Random (Random, StdGen, newStdGen, randomR)

data Shape = Triangle | Square deriving (Eq, Show)
instance Component Shape where type Storage Shape = Map Shape

newtype Position = Position (V2 Float) deriving (Show)
instance Component Position where type Storage Position = Map Position

newtype Velocity = Velocity (V2 Float) deriving (Show)
instance Component Velocity where type Storage Velocity = Map Velocity

data Orbit = Orbit {speed :: Float, radius :: Float} deriving (Show)
instance Component Orbit where type Storage Orbit = Map Orbit

newtype Cooldown = Cooldown Float deriving (Show)
instance Component Cooldown where type Storage Cooldown = Map Cooldown

newtype Bullet = Bullet Shape deriving (Show)
instance Component Bullet where type Storage Bullet = Map Bullet

newtype Dice = Dice StdGen deriving (Show)
instance Component Dice where type Storage Dice = Unique Dice

newtype Frame = Frame Int deriving (Show)
instance Semigroup Frame where Frame a <> Frame b = Frame (a + b)
instance Monoid Frame where mempty = Frame 0
instance Component Frame where type Storage Frame = Global Frame

makeWorld "World" [''Shape, ''Position, ''Velocity, ''Orbit, ''Cooldown, ''Bullet, ''Dice, ''Frame]

deriving instance Generic World

type Kinetic = (Position, Velocity)

data Game = Game
  { phase :: !Phase
  , world :: !World
  , history :: ![World]
  }

data Phase
  = Dueling
  | Halted Float (V2 Float)
  | Rewinding Int

snapshotInterval, historyLimit, framesPerRewoundSnapshot :: Int
snapshotInterval = 10
historyLimit = 60
framesPerRewoundSnapshot = 2

arenaRadius, bulletSpeed, aimError, dodgeRange, dodgeSpeed, hitRadius, hitWarning, haltDuration :: Float
arenaRadius = 220
bulletSpeed = 260
aimError = 0.35
dodgeRange = 80
dodgeSpeed = 130
hitRadius = 14
hitWarning = 0.08
haltDuration = 0.8

roll :: (Random a) => (a, a) -> System World a
roll range = do
  Dice gen <- get global
  let (value, gen') = randomR range gen
  set global $ Dice gen'
  pure value

rejiggle :: System World ()
rejiggle = liftIO newStdGen >>= set global . Dice

rollOrbit :: System World Orbit
rollOrbit = do
  clockwise <- roll (False, True)
  pace <- roll (50, 130)
  Orbit (if clockwise then negate pace else pace) <$> roll (60, 140)

initialize :: System World ()
initialize = do
  rejiggle
  for_ [(Triangle, V2 (-120) 0), (Square, V2 120 0)] $ \(shape, start) -> do
    orbit <- rollOrbit
    newEntity_ (shape, Position start, Velocity 0, orbit, Cooldown 1)

rivalsOf :: Shape -> System World [Kinetic]
rivalsOf shape = collect $ \(other, kinetic) -> kinetic <$ guard (other /= shape)

bulletsAgainst :: Shape -> System World [Kinetic]
bulletsAgainst shape = collect $ \(Bullet shooter, kinetic) -> kinetic <$ guard (shooter /= shape)

changeOrbits :: System World ()
changeOrbits = cmapM $ \orbit@Orbit{} -> do
  whim <- roll (0, 1 :: Float)
  if whim < 0.02 then rollOrbit else pure orbit

steer :: System World ()
steer = cmapM $ \(shape, Position p, Velocity v, Orbit{speed, radius}) -> do
  rivals <- rivalsOf shape
  bullets <- bulletsAgainst shape
  let
    outward = normalize p
    around = speed *^ perp outward
    towardsOrbit = (2 * (radius - norm p)) *^ outward
    apart = sum [(6000 / quadrance (p - q)) *^ (p - q) | (Position q, _) <- rivals]
    sidestep = sum [dodgeSpeed *^ normalize (p - q - project u (p - q)) | (Position q, Velocity u) <- bullets, distance p q < dodgeRange]
  pure . Velocity $ lerp 0.08 (around + towardsOrbit + apart + sidestep) v

shoot :: Float -> System World ()
shoot dT = cmapM $ \(shape, Position p, Cooldown remaining) ->
  if remaining > 0 then
    pure $ Cooldown (remaining - dT)
  else do
    rivals <- rivalsOf shape
    for_ rivals $ \(Position q, Velocity u) -> do
      deviation <- roll (-aimError, aimError)
      let
        predicted = q + (distance p q / bulletSpeed) *^ u
        aim = angle $ unangle (predicted - p) + deviation
      newEntity_ (Bullet shape, Position p, Velocity (bulletSpeed *^ aim))
    Cooldown <$> roll (0.25, 0.9)

move :: Float -> System World ()
move dT = cmap $ \(Position p, Velocity v) -> Position (p + dT *^ v)

clearBullets :: System World ()
clearBullets = cmap $ \bullet@(Bullet _, Position p, Velocity _) ->
  if norm p < arenaRadius then Just bullet else Nothing

simulate :: Float -> System World ()
simulate dT = do
  modify global $ \(Frame n) -> Frame (n + 1)
  changeOrbits
  steer
  shoot dT
  move dT
  clearBullets

isAboutToHit :: Kinetic -> Kinetic -> Bool
isAboutToHit (Position p, Velocity v) (Position q, Velocity u) =
  norm (offset - soonest *^ closing) < hitRadius
  where
    offset = q - p
    closing = v - u
    soonest = max 0 . min hitWarning $ dot offset closing / quadrance closing

endangered :: System World [V2 Float]
endangered = do
  bullets <- collect Just
  shapes <- collect Just
  pure
    [ position
    | (Bullet shooter, bullet) <- bullets
    , (shape, target@(Position position, _)) <- shapes
    , shape /= shooter
    , isAboutToHit bullet target
    ]

record :: [World] -> System World [World]
record snapshots = do
  Frame n <- get global
  if n `mod` snapshotInterval == 0 then do
    snapshot <- snapshotWorld
    pure . forceSpine . take historyLimit $ snapshot : snapshots
  else
    pure snapshots
  where
    forceSpine xs = length xs `seq` xs

step :: Float -> Game -> IO Game
step dT game@Game{phase, world, history} = case phase of
  Dueling -> runWith world $ do
    recorded <- record history
    simulate dT
    threat <- listToMaybe <$> endangered
    pure game{phase = maybe Dueling (Halted 0) threat, history = recorded}
  Halted elapsed threat
    | elapsed < haltDuration -> pure game{phase = Halted (elapsed + dT) threat}
    | otherwise -> pure game{phase = Rewinding 0}
  Rewinding framesLeft
    | framesLeft > 1 -> pure game{phase = Rewinding (framesLeft - 1)}
    | otherwise -> case history of
        latest : older -> pure game{phase = Rewinding framesPerRewoundSnapshot, world = latest, history = older}
        [] -> do
          runWith world rejiggle
          pure game{phase = Dueling}

handleEvent :: Event -> Game -> IO Game
handleEvent (EventKey (SpecialKey KeyEsc) Down _ _) _ = exitSuccess
handleEvent _ game = pure game

shapeColor :: Shape -> Color
shapeColor Triangle = azure
shapeColor Square = orange

shapePicture :: Shape -> Picture
shapePicture Triangle = polygon [(14, 0), (-9, 11), (-9, -11)]
shapePicture Square = rectangleSolid 19 19

translateTo :: V2 Float -> Picture -> Picture
translateTo (V2 x y) = translate x y

faceCenter :: V2 Float -> Picture -> Picture
faceCenter p = rotate (negate . degrees . unangle $ negate p)
  where
    degrees radians = radians * 180 / pi

drawWorld :: System World Picture
drawWorld = do
  bullets <- foldDraw $ \(Bullet shooter, Position p) ->
    translateTo p . color (light $ shapeColor shooter) $ circleSolid 3
  shapes <- foldDraw $ \(shape, Position p) ->
    translateTo p . faceCenter p . color (shapeColor shape) $ shapePicture shape
  Frame n <- get global
  let
    border = color (greyN 0.3) $ circle arenaRadius
    label = translate (-230) 225 . scale 0.12 0.12 . color (greyN 0.6) . Text $ "frame " ++ show n
  pure $ border <> bullets <> shapes <> label

drawHistory :: Int -> Picture
drawHistory size = foldMap tick [0 .. historyLimit - 1]
  where
    tick i = translate (fromIntegral i * 7 - 206) (-238) . color (tickColor i) $ rectangleSolid 4 10
    tickColor i = if i < size then greyN 0.8 else greyN 0.2

drawPhase :: Phase -> Picture
drawPhase phase = case phase of
  Dueling -> blank
  Halted elapsed threat -> translateTo threat $ drawShockwave (min 1 $ elapsed / haltDuration)
  Rewinding _ -> translate 215 232 . color white $ foldMap arrow [0, 14]
  where
    arrow x = translate x 0 $ polygon [(-7, 0), (5, 8), (5, -8)]

drawShockwave :: Float -> Picture
drawShockwave progress = foldMap ring [0, 0.15, 0.3] <> foldMap ray [0, 30 .. 330]
  where
    faded = withAlpha (1 - progress)
    ring delay = color (faded white) $ thickCircle (120 * max 0 (progress - delay)) (6 * (1 - progress))
    ray degrees = rotate degrees . color (faded yellow) $ line [(20 + 60 * progress, 0), (30 + 110 * progress, 0)]

draw :: Game -> IO Picture
draw Game{phase, world, history} = do
  picture <- runWith world drawWorld
  pure $ picture <> drawHistory (length history) <> drawPhase phase

main :: IO ()
main = do
  world <- initWorld
  runWith world initialize
  playIO (InWindow "Rewind" (500, 500) (10, 10)) black 60 Game{phase = Dueling, world, history = []} draw handleEvent step
