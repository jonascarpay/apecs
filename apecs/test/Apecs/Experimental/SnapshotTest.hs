{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Apecs.Experimental.SnapshotTest (runTests) where

import GHC.Generics (Generic)
import Test.QuickCheck hiding (collect)

import Apecs
import Apecs.Experimental.Snapshot (snapshotWorld)

newtype Mapped = Mapped Int deriving (Eq, Show, Arbitrary)
instance Component Mapped where type Storage Mapped = Map Mapped

newtype Cached = Cached Int deriving (Eq, Show, Arbitrary)
instance Component Cached where type Storage Cached = Cache 2 (Map Cached)

newtype Single = Single Int deriving (Eq, Show, Arbitrary)
instance Component Single where type Storage Single = Unique Single

newtype Shared = Shared [Int] deriving (Eq, Show, Arbitrary, Semigroup, Monoid)
instance Component Shared where type Storage Shared = Global Shared

makeWorld "World" [''Mapped, ''Cached, ''Single, ''Shared]

deriving instance Generic World

data Action
  = Spawn Mapped Cached
  | SetMapped Entity Mapped
  | SetCached Entity Cached
  | SetSingle Entity Single
  | SetShared Shared
  | DestroyMapped Entity
  | DestroyCached Entity
  | DestroySingle Entity
  deriving (Show)

instance Arbitrary Action where
  arbitrary =
    oneof
      [ Spawn <$> arbitrary <*> arbitrary
      , SetMapped <$> collidingEntity <*> arbitrary
      , SetCached <$> collidingEntity <*> arbitrary
      , SetSingle <$> collidingEntity <*> arbitrary
      , SetShared <$> arbitrary
      , DestroyMapped <$> collidingEntity
      , DestroyCached <$> collidingEntity
      , DestroySingle <$> collidingEntity
      ]
    where
      collidingEntity = Entity <$> choose (0, 7)

perform :: Action -> System World ()
perform action = case action of
  Spawn mapped cached -> newEntity_ (mapped, cached)
  SetMapped ety mapped -> set ety mapped
  SetCached ety cached -> set ety cached
  SetSingle ety single -> set ety single
  SetShared value -> set global value
  DestroyMapped ety -> destroy ety (Proxy @Mapped)
  DestroyCached ety -> destroy ety (Proxy @Cached)
  DestroySingle ety -> destroy ety (Proxy @Single)

data Contents = Contents
  { mappeds :: [(Mapped, Entity)]
  , cacheds :: [(Cached, Entity)]
  , singles :: [(Single, Entity)]
  , shared :: Shared
  , counter :: EntityCounter
  }
  deriving (Eq, Show)

contents :: World -> IO Contents
contents world =
  runWith world $
    Contents
      <$> collect Just
      <*> collect Just
      <*> collect Just
      <*> get global
      <*> get global

performAll :: World -> [Action] -> IO ()
performAll world = runWith world . mapM_ perform

populated :: [Action] -> IO World
populated actions = do
  world <- initWorld
  performAll world actions
  pure world

prop_snapshotPreservesContents :: [Action] -> Property
prop_snapshotPreservesContents setup = ioProperty $ do
  world <- populated setup
  snapshot <- runWith world snapshotWorld
  expected <- contents world
  actual <- contents snapshot
  pure $ actual === expected

prop_snapshotIgnoresOriginalChanges :: [Action] -> [Action] -> Property
prop_snapshotIgnoresOriginalChanges setup changes = ioProperty $ do
  world <- populated setup
  before <- contents world
  snapshot <- runWith world snapshotWorld
  performAll world changes
  after <- contents snapshot
  pure $ after === before

prop_originalIgnoresSnapshotChanges :: [Action] -> [Action] -> Property
prop_originalIgnoresSnapshotChanges setup changes = ioProperty $ do
  world <- populated setup
  before <- contents world
  snapshot <- runWith world snapshotWorld
  performAll snapshot changes
  after <- contents world
  pure $ after === before

prop_snapshotReplaysLikeOriginal :: [Action] -> [Action] -> Property
prop_snapshotReplaysLikeOriginal setup changes = ioProperty $ do
  world <- populated setup
  snapshot <- runWith world snapshotWorld
  performAll world changes
  performAll snapshot changes
  expected <- contents world
  actual <- contents snapshot
  pure $ actual === expected

return []

runTests :: IO Bool
runTests = $quickCheckAll
