{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables, RankNTypes #-}
{-# LANGUAGE TypeApplications, TypeOperators #-}
{-# LANGUAGE TupleSections, LambdaCase, BangPatterns #-}
module Diagram.JointType.Evolution.MutBooks
  (module Diagram.JointType.Evolution.MutBooks) where

import Prelude hiding (lookup)

import Control.Monad
import Control.Lens hiding (both,last1,Index,(:>),index)
import Control.Monad.State.Strict

import Data.Ord
import Data.Maybe
import Data.Tuple.Extra
import qualified Data.List.Extra as L

import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector.Mutable as MV

import Diagram.Counts
import Diagram.String
import Diagram.Primitive (PrimMonad(..))

import Diagram.JointType.Evolution.Mutation (Mutation(..))
import Diagram.JointType.Evolution.MutEntry (MutEntry(..))
import qualified Diagram.JointType.Evolution.Information as Info

import Diagram.Util

---------------
-- MUT BOOKS --
---------------

type MutBooksT m = StateT (MutBooks (PrimState m)) m
data MutBooks s = MutBooks
  { _addLeftBooks  :: !Books1
  , _addRightBooks :: !Books1
  , _add2Books     :: !Books2
  , _delLeftBooks  :: !Books1
  , _delRightBooks :: !Books1
  , _del2Books     :: !Books2
  , _byAffected    :: !(MV.MVector s (Set Mutation))}

type Books1 = Books_ IntMap
type Books2 = Books_ (Map (Int,Int)) -- TODO?: IntMap `Compose` IntMap
data Books_ ix = Books
  { _byDnm     :: !(Map (Down Int) (ix MutEntry)) -- max dnm will min loss
  , _byDnsLoss :: !(Map Double     (ix MutEntry)) -- min loss is min loss
  , _bySym     :: !(ix MutEntry) }

makeLenses ''Books_
makeLenses ''MutBooks

---------------
-- INTERFACE --
---------------

empty :: PrimMonad m => Int -> m (MutBooks (PrimState m))
empty m = MutBooks e1 e1 e2 e1 e1 e2 <$> MV.replicate m Set.empty
  where e1 = empty1
        e2 = empty2

entries :: MutBooks s -> [MutEntry]
entries (MutBooks als ars a2s dls drs d2s _) =
  entries1 als ++ entries1 ars ++ entries2 a2s
  ++ entries1 dls ++ entries1 drs ++ entries2 d2s

fromList :: PrimMonad m => Int -> [MutEntry] -> m (MutBooks (PrimState m))
fromList m es = empty m >>= execStateT (mapM_ insert es)

(!) :: MutBooks s -> Mutation -> MutEntry
(!) books mut = fromMaybe err' $ lookup mut books
  where err' = err $ "(!): entry " ++ show mut ++ " not in books."
infixl 9 !

lookup :: Mutation -> MutBooks s -> Maybe MutEntry
lookup = \case
  AddLeft  s0 -> lookup1 s0  . _addLeftBooks
  AddRight s1 -> lookup1 s1 . _addRightBooks
  Add2  s0 s1 -> lookup2 s0 s1  . _add2Books
  DelLeft  s0 -> lookup1 s0  . _delLeftBooks
  DelRight s1 -> lookup1 s1 . _delRightBooks
  Del2  s0 s1 -> lookup2 s0 s1  . _del2Books

-- | Insert an entry in the books
insert :: PrimMonad m => MutEntry -> MutBooksT m ()
insert e@(ME mut _ (Counts ddns) _ _) = do
  case mut of
    AddLeft  s0 -> addLeftBooks  %= insert1 s0 e
    AddRight s1 -> addRightBooks %= insert1 s1 e
    Add2  s0 s1 -> add2Books     %= insert2 s0 s1 e
    DelLeft  s0 -> delLeftBooks  %= insert1 s0 e
    DelRight s1 -> delRightBooks %= insert1 s1 e
    Del2  s0 s1 -> del2Books     %= insert2 s0 s1 e
  affected <- use byAffected
  forM_ (IM.keys ddns) $ MV.modify affected $ Set.insert mut

-- | Delete an entry from the books. Assumes an entry in the books is
-- associated with that mutation.
delete :: PrimMonad m => Mutation -> MutBooksT m ()
delete mut = do
  (ME _ _ (Counts ddns) _ _) <- case mut of
    AddLeft  s0 -> addLeftBooks  %%= findDelete1 s0
    AddRight s1 -> addRightBooks %%= findDelete1 s1
    Add2  s0 s1 -> add2Books     %%= findDelete2 s0 s1
    DelLeft  s0 -> delLeftBooks  %%= findDelete1 s0
    DelRight s1 -> delRightBooks %%= findDelete1 s1
    Del2  s0 s1 -> del2Books     %%= findDelete2 s0 s1
  affected <- use byAffected
  forM_ (IM.keys ddns) $ MV.modify affected $ Set.delete mut

-- | Delete the old entry associated with the mutation of the given
-- entry and insert the new one. Assumes the entry's mutation had an
-- entry.
update :: PrimMonad m => MutEntry -> MutBooksT m ()
update e@(ME mut _ _ _ _) = delete mut >> insert e

affectedMuts :: PrimMonad m => MutBooks (PrimState m) -> Sym -> m (Set Mutation)
affectedMuts mb = MV.read (mb^.byAffected)

findMinLoss :: Int -> Int -> Int -> (Int, Int) -> MutBooks s -> (Double, MutEntry)
findMinLoss m bigN nm ab books = L.minimumOn fst $ catMaybes $
                                 zipWith (fmap . first . (+)) dimMutLosses $
                                 zipWith ($) findMinLosses dnmLossFns
  where
    MutBooks als ars a2s dls drs d2s _ = books
    dimMutLosses = Info.dimMutLosses m bigN nm ab -- dimLoss
    dnmLossFns = Info.dnmMutLoss m bigN nm <$> Info.vm's ab
    findMinLosses = [ flip findMinLoss1 als -- == dnmLoss + dnsLoss
                    , flip findMinLoss1 ars -- "
                    , flip findMinLoss2 a2s -- "
                    , flip findMinLoss1 dls -- "
                    , flip findMinLoss1 drs -- "
                    , flip findMinLoss2 d2s ] -- "

-----------------
-- BOILERPLATE --
-----------------

empty1 :: Books1
empty1 = Books M.empty M.empty IM.empty

empty2 :: Books2
empty2 = Books M.empty M.empty M.empty

entries1 :: Books1 -> [MutEntry]
entries1 = IM.elems . _bySym

entries2 :: Books2 -> [MutEntry]
entries2 = M.elems . _bySym

lookup1 :: Sym -> Books1 -> Maybe MutEntry
lookup1 s = IM.lookup s . _bySym

lookup2 :: Sym -> Sym -> Books2 -> Maybe MutEntry
lookup2 s0 s1 = M.lookup (s0,s1) . _bySym

insert1 :: Sym -> MutEntry -> Books1 -> Books1
insert1 s e@(ME mut dnsLoss _ dnm _) (Books dnmIx dnsIx symIx) =
  Books dnmIx' dnsIx' symIx'
  where
    singl = IM.singleton s e
    insrt col _ = IM.insertWith col s e
    dnmIx' = M.insertWith (insrt dnmCol) (Down dnm) singl dnmIx
    dnsIx' = M.insertWith (insrt dnsCol)    dnsLoss singl dnsIx
    symIx' = IM.insertWith symCol s e symIx

    err' = err . (("insert: collision inserting entry for " ++ show mut) ++)
    dnmCol = err' " in dnm-map"
    dnsCol = err' " in dns-map"
    symCol = err' " in sym-map"

insert2 :: Sym -> Sym -> MutEntry -> Books2 -> Books2
insert2 s0 s1 e@(ME mut dnsLoss _ dnm _) (Books dnmIx dnsIx symIx) =
  Books dnmIx' dnsIx' symIx'
  where
    s0s1 = (s0,s1)
    singl = M.singleton s0s1 e
    insrt col _ = M.insertWith col s0s1 e
    dnmIx' = M.insertWith (insrt dnmCol) (Down dnm) singl dnmIx
    dnsIx' = M.insertWith (insrt dnsCol)    dnsLoss singl dnsIx
    symIx' = M.insertWith symCol s0s1 e symIx

    err' = err . (("insert: collision inserting entry for " ++ show mut) ++)
    dnmCol = err' " in dnm-map"
    dnsCol = err' " in dns-map"
    symCol = err' " in sym-map"

findDelete1 :: Sym -> Books1 -> (MutEntry, Books1)
findDelete1 s (Books dnmIx dnsIx symIx) = (e, Books dnmIx' dnsIx' symIx')
  where
    dnmIx' = M.update (nothingIf IM.null . IM.delete s) (Down dnm) dnmIx
    dnsIx' = M.update (nothingIf IM.null . IM.delete s) dnsLoss dnsIx
    (e@(ME _ dnsLoss _ dnm _), symIx') = imFindDelete s symIx

imFindDelete :: Int -> IntMap a -> (a, IntMap a)
imFindDelete k = first (fromMaybe err')
               . IM.updateLookupWithKey (\_ _ -> Nothing) k
  where err' = err $ "imFindDelete: key not in map: " ++ show k

findDelete2 :: Sym -> Sym -> Books2 -> (MutEntry, Books2)
findDelete2 s0 s1 (Books dnmIx dnsIx symIx) = (e, Books dnmIx' dnsIx' symIx')
  where
    s0s1 = (s0,s1)
    dnmIx' = M.update (nothingIf M.null . M.delete s0s1) (Down dnm) dnmIx
    dnsIx' = M.update (nothingIf M.null . M.delete s0s1) dnsLoss dnsIx
    (e@(ME _ dnsLoss _ dnm _), symIx') = findDelete s0s1 symIx

findDelete :: (Show k, Ord k) => k -> Map k a -> (a, Map k a)
findDelete k = first (fromMaybe err')
               . M.updateLookupWithKey (\_ _ -> Nothing) k
  where err' = err $ "findDelete: key not in map: " ++ show k

-- | Given dnmLoss function
findMinLoss1 :: (Int -> Double) -> Books1 -> Maybe (Double, MutEntry)
findMinLoss1 = findMinLoss_ IM.elems

-- | Given dnmLoss function
findMinLoss2 :: (Int -> Double) -> Books2 -> Maybe (Double, MutEntry)
findMinLoss2 = findMinLoss_ M.elems

findMinLoss_ :: (ix MutEntry -> [MutEntry]) -> (Int -> Double) ->
                Books_ ix -> Maybe (Double, MutEntry)
findMinLoss_ elems dnmLoss (Books dnmIx dnsIx _)
  | M.null dnmIx = Nothing
  | otherwise = Just $ minimumSum elems
      (\(ME _ _ _ dnm _) -> Down dnm)    (dnmLoss . getDown) dnmIx
      (\(ME _ dnsLoss _ _ _) -> dnsLoss) id                  dnsIx

----------
-- MISC --
----------

-- TODO: call with an initial (minVal, minR) pair (choose one
-- arbitrarily for first mut type, then carry previous best to cut down
-- on subsequent calls for the other mut types), with functions `inv_f`
-- and `inv_g` to compute bounds from it (would need an inverse gamma
-- function to call with dnmLoss function)
minimumSum :: (Ord a, Ord b) => (es -> [e]) -> -- TODO?: NonEmpty?
              (e -> a) -> (a -> Double) -> Map a es ->
              (e -> b) -> (b -> Double) -> Map b es -> (Double, e)
minimumSum elems getA f byA0 getB g byB0 =
  let ((minA, esA), byA) = M.deleteFindMin byA0 -- pop A
      (maxB, eA) = L.minimumOn fst $ toFst getB <$> elems esA
      valA = f minA + g maxB
      (byB, _, _) = M.splitLookup maxB byB0
  in if M.null byB then (valA, eA) else
    let
      ((minB, esB), byB') = M.deleteFindMin byB -- pop B
      (maxA, eB) = L.minimumOn fst $ toFst getA <$> elems esB
      valB = f maxA + g minB
      (byA', _, _) = M.splitLookup maxA byA

      (minVal, minE) | valA <= valB = (valA, eA)
                     | otherwise    = (valB, eB)

  in go minVal minE byA' maxA byB' maxB

  where
    go !minVal !minE !byA !maxA !byB !maxB
      | M.null byA || M.null byB = (minVal, minE) -- base case

      | M.size byA <= M.size byB = -- pop A
          let ((a, es), byA') = M.deleteFindMin byA
              (b, e) = L.minimumOn fst $ toFst getB <$> elems es
              val = f a + g b
              (byB', maxB') | b < maxB = (fst3 $ M.splitLookup b byB, b)
                            | otherwise = (byB, maxB)
              (minVal', minE') | val < minVal = (val, e)
                               | otherwise = (minVal, minE)
          in go minVal' minE' byA' maxA byB' maxB'

      | otherwise = -- pop B
          let ((b, es), byB') = M.deleteFindMin byB
              (a, e) = L.minimumOn fst $ toFst getA <$> elems es
              val = f a + g b
              (byA', maxA') | a < maxA = (fst3 $ M.splitLookup a byA, a)
                            | otherwise = (byA, maxA)
              (minVal', minE') | val < minVal = (val, e)
                               | otherwise = (minVal, minE)
          in go minVal' minE' byA' maxA' byB' maxB

err :: String -> a
err = error . ("MutBooks." ++)
