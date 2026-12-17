{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TupleSections #-}
module Diagram.StringState (module Diagram.StringState) where

import System.IO
import Control.Lens
import Control.Monad.State.Strict

import Data.Word (Word8)
import qualified Data.Vector.Unboxed as U

import Streaming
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
fromHandle h = flip fromBytes bs . fromInteger @Int =<< liftIO (hFileSize h)
  where bs = Q.unpack $ Q.fromHandle h

-- | Construction from bytes given the number of bytes (N)
fromBytes :: (MonadIO m, PrimMonad m) => Int -> Stream (Of Word8) m r ->
             m (StringState (PrimState m))
fromBytes bigN bs = do
  (allCIs, (dly, ns)) <-
    CIs.fromStream $ -- allCIs
    S.zip (S.enumFrom 0) $ -- zip [0,1,2..] (indexes)
    D.fromStream @_ @U.MVector bigN $ S.copy $ -- dly
    S.map fromEnum $ -- i8 -> i64
    fmap fst $ -- discard r
    Counts.fromBytes $ S.copy $ -- ns
    withPB bigN "Reading string for the first time" $ bs

  return $ ES 256 bigN ns allCIs dly
{-# SPECIALIZE fromBytes :: Int -> Stream (Of Word8) IO r ->
                            IO (StringState RealWorld) #-}
