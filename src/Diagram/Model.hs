{-# LANGUAGE LambdaCase, BangPatterns #-}
module Diagram.Model (module Diagram.Model) where

import Control.Monad.Primitive (PrimMonad,PrimState)

import Data.Word
import qualified Data.Vector.Unboxed as U

import Streaming

import qualified Diagram.Simple as Simple
import Diagram.Dynamic (BoxedVec, UnboxedVec)
import qualified Diagram.Dynamic as Dyn

import Diagram.JointType (JointType)

data Model s = Model {
  types :: !(BoxedVec s JointType), -- :: [m - 256]JointType
  stringLen :: !Int, -- N
  nCounts :: !(UnboxedVec s Int), -- ns :: [m]Int
  kCounts :: !(UnboxedVec s Int)  -- ks :: [m - 256]Int
}

numSymbols :: Model m -> Int
numSymbols = (256+) . Dyn.length . types

------------------
-- CONSTRUCTION --
------------------

-- | Construction from bytes
emptyFromAtoms :: PrimMonad m => Stream (Of Word8) m r ->
                  m (Model (PrimState m), r)
emptyFromAtoms ss = do
  ts <- Dyn.new
  (nv,r) <- Simple.countAtoms ss
  let n = U.foldl' (+) 0 nv
  ns <- Dyn.thaw nv
  ks <- Dyn.new
  return (Model ts n ns ks, r)
