{-# LANGUAGE LambdaCase, BangPatterns #-}
module Diagram.Model (module Diagram.Model) where

import Control.Monad.Primitive (PrimMonad,PrimState)

import Data.Word
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Generic.Mutable as MV

import Streaming
import qualified Streaming.Prelude as S

import Diagram.Dynamic (BoxedVec, UnboxedVec)
import qualified Diagram.Dynamic as Dyn

import Diagram.String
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
  (nv,r) <- countAtoms ss
  let n = U.foldl' (+) 0 nv
  ns <- Dyn.thaw nv
  ks <- Dyn.new
  return (Model ts n ns ks, r)

-- | Histogram of the 256 bytes in a stream
countAtoms :: PrimMonad m => Stream (Of Word8) m r -> m (U.Vector Int, r)
countAtoms = histogram 256 . S.map fromEnum

-- TODO: move to Diagram.Simple?
histogram :: PrimMonad m => Int -> Stream (Of Int) m r -> m (U.Vector Int, r)
histogram bigN ss = do
  mv <- MV.replicate bigN 0
  r <- S.effects $ S.mapM (MV.modify mv (+1)) ss
  v <- U.freeze mv
  return (v, r)

-- | Count the constructable joints in a stream
-- TODO: move to another module
countJointsM :: Monad m => Stream (Of Int) m r -> m (Map (Sym,Sym) Int, r)
countJointsM = countJointsM_ M.empty

countJointsM_ :: Monad m => Map (Sym,Sym) Int -> Stream (Of Int) m r ->
                            m (Map (Sym,Sym) Int, r)
countJointsM_ m0 ss0 = (S.next ss0 >>=) $ \case
  Left r -> return (m0, r)
  Right (s0,ss0') -> go m0 s0 ss0'
  where
    go !m s0 ss = (S.next ss >>=) $ \case
      Left r -> return (m,r) -- end
      Right (s1,ss') -> (S.next ss' >>=) $ \case
        Left r -> return (m', r) -- last joint
        Right (s2,ss'') | s0 == s1 && s1 == s2 ->
                            countJointsM_ m' $ S.yield s2 >> ss'' -- even
                        | otherwise -> go m' s1 $ S.yield s2 >> ss'' -- odd
        where m' = M.insertWith (+) (s0,s1) 1 m
