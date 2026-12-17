{-# LANGUAGE InstanceSigs #-}
module Diagram.Counts (module Diagram.Counts, Group(..)) where

import Control.Monad.Primitive (PrimMonad)

import Data.Word
import Data.Group
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Generic.Mutable as MV

import Streaming
import qualified Streaming.Prelude as S

import Diagram.Sym

type Count = Int
newtype Counts = Counts { fromCounts :: IntMap Int } deriving (Show,Eq,Ord)
instance Semigroup Counts where
  (<>) :: Counts -> Counts -> Counts
  Counts im <> Counts im' =
    Counts $ IM.mergeWithKey add id id im im'
    where add _ a b | res == 0  = Nothing
                    | otherwise = Just res
            where res = a + b
instance Monoid Counts where
  mempty :: Counts
  mempty = Counts IM.empty
instance Group Counts where
  invert :: Counts -> Counts
  invert = Counts . fmap negate . fromCounts

  (~~) :: Counts -> Counts -> Counts
  Counts im ~~ Counts im' =
    Counts $ IM.mergeWithKey add id (fmap negate) im im'
    where add _ a b | a == b = Nothing
                    | otherwise = Just $ a - b

  pow :: Integral x => Counts -> x -> Counts
  pow (Counts im) n = Counts $ fmap (^n) im

------------------
-- CONSTRUCTION --
------------------

fromBytes :: PrimMonad m => Stream (Of Word8) m r -> m (Counts, r)
fromBytes = fromStream 256 . S.map fromEnum
{-# SPECIALIZE fromBytes :: Stream (Of Word8) IO r -> IO (Counts, r) #-}

fromStream :: PrimMonad m => Int -> Stream (Of Int) m r -> m (Counts, r)
fromStream bigN ss = do
  mv <- MV.replicate bigN 0
  r <- S.effects $ S.mapM (MV.modify mv (+1)) ss
  im <- IM.fromDistinctAscList . filter ((>0) . snd) . zip [0..] . U.toList
        <$> U.freeze mv
  return (Counts im, r)
{-# SPECIALIZE fromStream :: Int -> Stream (Of Int) IO r -> IO (Counts, r) #-}

-------------
-- METHODS --
-------------

-- | bigN, stringLen
total :: Counts -> Int
total = sum . fromCounts

(!) :: Counts -> Sym -> Count
(!) = (IM.!) . fromCounts

lookup :: Sym -> Counts -> Maybe Count
lookup s = IM.lookup s . fromCounts

toList :: Counts -> [(Sym,Count)]
toList = IM.toList . fromCounts

elems :: Counts -> [Count]
elems = IM.elems . fromCounts
