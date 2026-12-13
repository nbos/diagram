{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE LambdaCase, BangPatterns #-}
module Diagram.Model (module Diagram.Model) where

import Control.Lens
import Control.Monad.Primitive (PrimMonad,PrimState)

import Data.Word (Word8)
import qualified Data.Vector.Unboxed as U
import Streaming

import qualified Diagram.Dynamic as Dyn
import qualified Diagram.Simple as Simple
import Diagram.JointType (JointType)
import qualified Diagram.JointType as JT
import qualified Diagram.Model.Information as Info

import Diagram.Util

data Model s = Model
  { _stringLen :: !Int -- N
  , _types :: !(Dyn.Boxed s JointType) -- :: [m - 256]JointType
  , _symCounts :: !(Dyn.Unboxed s Int) } -- ns :: [m]Int
makeLenses ''Model

-- | Number of symbols (type)
numSymbols :: Model s -> Int
numSymbols = Dyn.length . _symCounts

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
  return (Model bigN ts ns, r)

-------------
-- METHODS --
-------------

codeLen :: PrimMonad m => Model (PrimState m) -> m Int
codeLen mdl = sum <$> codeLenComponents mdl

codeLenComponents :: PrimMonad m => Model (PrimState m) -> m [Int]
codeLenComponents mdl@(Model bigN ts ns) = do
  dims <- JT.dims <<$>> Dyn.toList ts
  nsL <- Dyn.toList ns
  return [ Info.mLen m
         , Info.tsLen m dims
         , Info.bigNLen bigN
         , Info.nsLen m bigN
         , Info.pLen bigN nsL ]
  where
    m = numSymbols mdl
