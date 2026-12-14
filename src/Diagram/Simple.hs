{-# LANGUAGE BangPatterns, LambdaCase #-}
module Diagram.Simple (module Diagram.Simple) where

import Control.Monad.Primitive (PrimMonad)

import Data.Word
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Generic.Mutable as MV

import Streaming
import qualified Streaming.Prelude as S

import Diagram.String
import Diagram.Counts
import qualified Diagram.UnionType as UT
import Diagram.JointType (JointType(JT))

import Diagram.Util

-- | Return a histogram of the counts of symbols in the given string
symCounts :: [Sym] -> IntMap Count
symCounts = go IM.empty
  where
    go !ns [] = ns
    go !ns (s:ss) = go (inc s ns) ss
    inc s = IM.insertWith (+) s 1

-- | Substitute joints satisfying the given type with a given symbol in
-- the given string
subst :: JointType -> Sym -> [Sym] -> [Sym]
subst (JT u0 u1) s01 = go
  where
    go [] = []
    go [s] = [s]
    go (s0:s1:ss)
      | s0 `UT.member` u0
      , s1 `UT.member` u1 = s01 : go ss
      | otherwise = s0 : go (s1:ss)

-- | Return the symbol counts after the introduction of a given joint
-- type, without the count of the introduced symbol
newSymCounts :: JointType -> [Sym] -> IntMap Count
newSymCounts = IM.delete (-1) . symCounts .: flip subst (-1)

-- | Histogram of the 256 bytes in a stream
countAtoms :: PrimMonad m => Stream (Of Word8) m r -> m (U.Vector Int, r)
countAtoms = histogram 256 . S.map fromEnum

histogram :: PrimMonad m => Int -> Stream (Of Int) m r -> m (U.Vector Int, r)
histogram bigN ss = do
  mv <- MV.replicate bigN 0
  r <- S.effects $ S.mapM (MV.modify mv (+1)) ss
  v <- U.freeze mv
  return (v, r)

-- | Count the constructable joints in a stream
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
