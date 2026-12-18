{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TupleSections #-}
module Diagram.StringState (module Diagram.StringState) where

import System.IO
import Control.Lens
import Control.Monad.State.Strict

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Vector.Unboxed as U

import qualified Streaming.Prelude as S
import qualified Streaming.ByteString as Q

import Diagram.Streaming ()
import Diagram.Primitive
import Diagram.Progress

import Diagram.Doubly (Doubly)
import qualified Diagram.Doubly.Internal as D

import Diagram.Joints (Joints)
import Diagram.Counts (Counts)
import qualified Diagram.Counts as Counts
import Diagram.ConstrIntervals.Internal (CIs)
import qualified Diagram.ConstrIntervals.Internal as CIs

data StringState s = ES
  { _numSymbols :: !Int -- m
  , _stringLen  :: !Int -- bigN
  , _symCounts  :: !Counts -- ns
  , _jointCIs   :: !(Joints CIs) -- jts
  , _doubly     :: !(Doubly s) } -- dly
makeLenses ''StringState

fromHandle :: Handle -> IO (StringState RealWorld)
fromHandle h = hSetBinaryMode h True
               >> BS.hGetContents h
               >>= fromByteString
{-# INLINE fromHandle #-}

fromByteString :: (MonadIO m, PrimMonad m) =>
                  ByteString -> m (StringState (PrimState m))
fromByteString bs = do
  let bigN = BS.length bs
  ns <- fmap fst $ Counts.fromBytes $
        withPB bigN "Counting symbols" $
        Q.unpack $ Q.fromStrict $ bs
  dly <- fmap fst $ D.fromStream @_ @U.MVector bigN $
         withPB bigN "Storing symbols" $
         S.map fromEnum $ Q.unpack $ Q.fromStrict $ bs
  allCIs <- fmap fst $ CIs.fromBytes $ S.zip (S.enumFrom 0) $
            withPB bigN "Indexing construction intervals" $
            S.map fromEnum $ Q.unpack $ Q.fromStrict $ bs
  return $ ES 256 bigN ns allCIs dly
{-# SPECIALIZE fromByteString :: ByteString -> IO (StringState RealWorld) #-}
