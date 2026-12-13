{-# LANGUAGE InstanceSigs #-}
module Diagram.String (module Diagram.String, Index, Group(..)) where

import Data.Group
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import Data.Vector.Unboxed.Mutable (MVector)

import Diagram.Doubly (Index)
import qualified Diagram.Doubly as D

type Sym = Int
type Len = Int
type Count = Int
type Doubly s = D.Doubly MVector s Sym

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
