{-# LANGUAGE InstanceSigs #-}
module Diagram.Counts (module Diagram.Counts, Group(..)) where

import Data.Group
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM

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
