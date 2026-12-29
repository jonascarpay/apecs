{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Apecs.Experimental.Snapshot
  ( snapshotWorld
  , ExplSnapshot (..)
  , GSnapshot (..)
  ) where

import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ask)
import Data.IORef (IORef, newIORef, readIORef)
import qualified Data.Vector.Generic.Mutable as GMV
import GHC.Generics

import Apecs.Core
import Apecs.Stores.Internal

-- | Each Store can tell us how to best snapshot it
class ExplSnapshot m s where
  explSnapshot :: s -> m s

-- | O(1). We just create a new IORef and copy the pointer to the Map into it
instance (MonadIO m) => ExplSnapshot m (Map c) where
  explSnapshot (Map ref) = Map <$> copyIORef ref

instance (MonadIO m) => ExplSnapshot m (Unique c) where
  explSnapshot (Unique ref) = Unique <$> copyIORef ref

-- | O(1)
instance (MonadIO m) => ExplSnapshot m (Global c) where
  explSnapshot (Global ref) = Global <$> copyIORef ref

instance (MonadIO m, ExplSnapshot m s, GMV.MVector v (Elem s)) => ExplSnapshot m (GCache v n s) where
  explSnapshot (Cache mask tags cache s) =
    Cache mask
      <$> liftIO (GMV.clone tags)
      <*> liftIO (GMV.clone cache)
      <*> explSnapshot s

{- | O(s). The entity counter is a ReadOnly Global, so we need these instances
for every world
-}
instance (Functor m, ExplSnapshot m s) => ExplSnapshot m (ReadOnly s) where
  explSnapshot (ReadOnly s) = ReadOnly <$> explSnapshot s

copyIORef :: (MonadIO m) => IORef a -> m (IORef a)
copyIORef ref = liftIO $ readIORef ref >>= newIORef

-- | The Generic part. Snapshot each part of our World and zip it back up into a new World.
class GSnapshot m a where
  gsnapshot :: a x -> m (a x)

-- | descend into data
instance (Functor m, GSnapshot m a) => GSnapshot m (D1 _1 a) where
  gsnapshot (M1 a) = M1 <$> gsnapshot a

-- | descend into ctors
instance (Functor m, GSnapshot m a) => GSnapshot m (C1 _1 a) where
  gsnapshot (M1 a) = M1 <$> gsnapshot a

-- | descend into fields
instance (Functor m, GSnapshot m a) => GSnapshot m (S1 _1 a) where
  gsnapshot (M1 a) = M1 <$> gsnapshot a

-- | dispatch to ExplSnapshot at the leaves
instance (Functor m, ExplSnapshot m a) => GSnapshot m (K1 _1 a) where
  gsnapshot (K1 a) = K1 <$> explSnapshot a

-- | product recursion
instance (Applicative m, GSnapshot m a, GSnapshot m b) => GSnapshot m (a :*: b) where
  gsnapshot (a :*: b) = (:*:) <$> gsnapshot a <*> gsnapshot b

snapshotWorld :: (Monad m, Generic world, GSnapshot m (Rep world)) => SystemT world m world
snapshotWorld = ask >>= lift . fmap to . gsnapshot . from
