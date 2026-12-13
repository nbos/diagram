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
import qualified Diagram.JointType as JT
import qualified Diagram.Model.Information as Info

import Diagram.Util

data Model s = Model {
  numSymbols :: !Int, -- m
  stringLen :: !Int, -- N
  types :: !(BoxedVec s JointType), -- :: [m - 256]JointType
  symCounts :: !(UnboxedVec s Int) -- ns :: [m]Int
}

------------------
-- CONSTRUCTION --
------------------

-- | Construction from bytes
emptyFromAtoms :: PrimMonad m => Stream (Of Word8) m r ->
                  m (Model (PrimState m), r)
emptyFromAtoms ss = do
  ts <- Dyn.new
  (nv,r) <- Simple.countAtoms ss
  let bigN = U.foldl' (+) 0 nv
  ns <- Dyn.thaw nv
  return (Model 256 bigN ts ns, r)

-------------
-- METHODS --
-------------

codeLen :: PrimMonad m => Model (PrimState m) -> m Int
codeLen mdl = do
  (mLen, tsLen, bigNLen, nsLen, pLen) <- codeLenComponents mdl
  return $ mLen + tsLen + bigNLen + nsLen + pLen

codeLenComponents :: PrimMonad m => Model (PrimState m) ->
                     m (Int, Int, Int, Int, Int)
codeLenComponents (Model m bigN ts ns) = do
  dims <- JT.dims <<$>> Dyn.toList ts
  nsL <- Dyn.toList ns
  return ( Info.mLen m
         , Info.tsLen m dims
         , Info.bigNLen bigN
         , Info.nsLen m bigN
         , Info.pLen bigN nsL )
