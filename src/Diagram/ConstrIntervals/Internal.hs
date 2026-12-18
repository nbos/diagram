{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables, RankNTypes #-}
{-# LANGUAGE BangPatterns, LambdaCase, TypeOperators, TupleSections #-}
{-# LANGUAGE InstanceSigs #-}
module Diagram.ConstrIntervals.Internal
  (module Diagram.ConstrIntervals.Internal) where

import GHC.Show

import Control.Monad hiding (join)
import Control.Lens hiding (Index,(:>))

import qualified Data.List as L
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.IntMap (IntMap)
import qualified Data.IntMap as IM
import qualified Data.Vector.Mutable as MV

import Streaming (Of(..), Stream)
import qualified Streaming.Prelude as S

import Diagram.Sym
import Diagram.Counts (Counts(..), Group((~~)))
import Diagram.Primitive (PrimMonad(..), RealWorld)
import Diagram.Pretty (pShow)

import Diagram.Doubly (Doubly, Index)
import Diagram.JointType (JointType(..))
import qualified Diagram.JointType as JT
import Diagram.ConstrInterval (CI(..))
import qualified Diagram.ConstrInterval as CI

import Diagram.Util

-- A set of construct[ion/ive] intervals, keeping track of the counts of
-- constructed symbols.

-- | Constructive Intervals. Joint concordance\/index. All construction
-- sites in corpus, as intervals, for fast join\/union but slower
-- delete\/subtract (have first to resolve each subtracted interval into
-- its super-interval).
data CIs = CIs
  { _jointType :: !JointType     -- :: (u0, u1)
  , _symCounts :: !Counts        -- :: s  --> n
  , _byHead    :: !(IntMap CI)   -- :: hd --> (hd, shd, len, tl, stl)
  , _byTail    :: !(IntMap CI) } -- :: tl --> (hd, shd, len, tl, stl)
  deriving(Eq) -- TODO: joint count?
makeLenses ''CIs

instance Show CIs where
  showsPrec :: Int -> CIs -> ShowS
  showsPrec p cis@(CIs jt ns bhd btl)
    | cis == empty = showString "empty" -- shorter
    | otherwise = showParen (p >= 11) $
                  showString "CIs {"
                  . showString "_jointType = " . showsPrec 0 jt
                  . showCommaSpace
                  . showString "_symCounts = " . showsPrec 0 ns
                  . showCommaSpace
                  . showString "_byHead = " . showsPrec 0 bhd
                  . showCommaSpace
                  . showString "_byTail = " . showsPrec 0 btl . showString "}"

toList :: CIs -> [CI]
toList = IM.elems . _byHead

-- | Count the number of constructions
jointCount :: CIs -> Int
jointCount (CIs _ (Counts ns) _ _) | odd sum_ns = error ""
                                   | otherwise = sum_ns `div` 2
  where sum_ns = sum ns

------------------
-- CONSTRUCTION --
------------------

-- | Empty set of construction intervals
empty :: CIs
empty = CIs JT.bot mempty e e
  where e = IM.empty

-- | A singleton set containing a singleton interval
singleton :: (Index,Sym) -> (Index,Sym) -> CIs
singleton is0@(i0,s0) is1@(i1,s1) = CIs jt ns bhd btl
  where jt = JT.singleton s0 s1
        ns = Counts $ IM.fromList [(s0,1),(s1,1)]
        ci = CI.singleton is0 is1
        bhd = IM.singleton i0 ci
        btl = IM.singleton i1 ci

-- OPTIMIZED --

-- | Flat row-major index for a joint @(s0,s1)@.
bytesKey :: Sym -> Sym -> Int
bytesKey s0 s1 =
  fromIntegral s0 * 256 + fromIntegral s1
{-# INLINE bytesKey #-}

-- | Inverse of 'bytesKey'.
keyBytes :: Int -> (Sym, Sym)
keyBytes i = ( fromIntegral (i `div` 256)
            , fromIntegral (i `mod` 256) )
{-# INLINE keyBytes #-}

-- | Optimized construction using a 256x256 mutable table of 'CIs'
-- instead of a 'Map' accumulator.
fromBytes :: PrimMonad m =>
  Stream (Of (Index,Sym)) m r -> m (Map (Sym,Sym) CIs, r)
fromBytes ss = do
  mv <- MV.replicate 65536 empty
  r <- fromBytes_ mv ss
  entries <- collect mv
  return (M.fromDistinctDescList entries, r)
  where
    collect v = go 0 []
      where
        go !i !acc
          | i >= 65536 = return acc
          | otherwise = do
              ci <- MV.unsafeRead v i
              go (i + 1) $ if ci == empty then acc
                           else (keyBytes i, ci) : acc
{-# SPECIALIZE fromBytes :: Stream (Of (Index,Sym)) IO r ->
                            IO (Map (Sym,Sym) CIs, r) #-}

fromBytes_ :: PrimMonad m =>
  MV.MVector (PrimState m) CIs -> Stream (Of (Index,Sym)) m r -> m r
fromBytes_ mv ss = (S.next ss >>=) $ \case
  Left r -> return r
  Right (is, ss') -> fromBytes_0 mv is ss'
{-# SPECIALIZE fromBytes_ :: MV.MVector RealWorld CIs ->
                             Stream (Of (Index,Sym)) IO r -> IO r #-}

fromBytes_0 :: PrimMonad m => MV.MVector (PrimState m) CIs -> (Index,Sym) ->
               Stream (Of (Index,Sym)) m r -> m r
fromBytes_0 mv is0@(i0,s0) ss = (S.next ss >>=) $ \case
  Left r -> return r
  Right (is1@(i1,s1), ss')
    | s0 /= s1 -> do
        let ci = CI i0 s0 2 i1 s1
            k  = bytesKey s0 s1
        old <- MV.unsafeRead mv k
        let new | old == empty = singleton is0 is1
                | otherwise = old & (symCounts %~ Counts
                                     . IM.insertWith (+) s0 1
                                     . IM.insertWith (+) s1 1
                                     . fromCounts)
                              & (byHead %~ IM.insertWithKey err' i0 ci)
                              & (byTail %~ IM.insertWithKey err' i1 ci)
        MV.unsafeWrite mv k $! new
        fromBytes_0 mv (i1,s1) ss'

    | otherwise -> do
        is :> ss'' <- S.toList $ S.map fst $ S.span ((s0 ==) . snd) ss'
        let len = length is + 2
            itl = last (i1 : is)
            constrlen = (len `div` 2) * 2
            k = bytesKey s0 s0
            ci = CI i0 s0 len itl s0
        old <- MV.unsafeRead mv k
        let old' | old == empty = empty { _jointType = JT.singleton s0 s0 }
                 | otherwise = old
            new = old' & (symCounts %~ Counts
                          . IM.insertWith (+) s0 constrlen
                          . fromCounts)
                  & (byHead %~ IM.insertWithKey err' i0 ci)
                  & (byTail %~ IM.insertWithKey err' itl ci)

        MV.unsafeWrite mv k $! new
        fromBytes_0 mv (itl,s0) ss''
  where
    err' :: (Show k, Show v0, Show v1) => k -> v0 -> v1 -> a
    err' = err . ("fromBytes: collision: " ++) . show .:. (,,)
{-# SPECIALIZE fromBytes_0 :: MV.MVector RealWorld CIs -> (Index,Sym) ->
                              Stream (Of (Index,Sym)) IO r -> IO r #-}
-- NAIVE --

-- | Construction, for every pair of symbols in the given source string,
-- of the set of continuous construction intervals.
fromStream :: Monad m => Stream (Of (Index,Sym)) m r -> m (Map (Sym,Sym) CIs, r)
fromStream = flip fromStream_ M.empty
{-# INLINE fromStream #-}

-- | Construction given a source string and an accumulator map keyed on
-- joints.
fromStream_ :: Monad m =>
  Stream (Of (Index,Sym)) m r -> Map (Sym,Sym) CIs -> m (Map (Sym,Sym) CIs, r)
fromStream_ ss m = (S.next ss >>=) $ \case
  Left r -> return (m, r)
  Right (is,ss') -> fromStream_0 is ss' m
{-# INLINE fromStream_ #-}

-- | Construction given a head symbol, the rest of the source string and
-- an accumulator map keyed on joints.
fromStream_0 :: Monad m => (Index,Sym) ->
  Stream (Of (Index,Sym)) m r -> Map (Sym,Sym) CIs -> m (Map (Sym,Sym) CIs, r)
fromStream_0 is0@(i0,s0) ss !m = (S.next ss >>=) $ \case
  Left r -> return (m, r)
  Right (is1@(i1,s1),ss')
    | s0 /= s1 -> fromStream_0 (i1,s1) ss' $
      let ci = CI i0 s0 2 i1 s1
      in flip3 M.insertWith (s0,s1) (singleton is0 is1) m $ \_ ->
        (symCounts %~ Counts . IM.insertWith (+) s0 1
                      . IM.insertWith (+) s1 1 . fromCounts)
        . (byHead %~ IM.insertWithKey err' i0 ci)
        . (byTail %~ IM.insertWithKey err' i1 ci)

    | otherwise -> do -- s0 == s1
        is :> ss'' <- S.toList $ S.map fst $ S.span ((s0 ==) . snd) ss'
        let len = length is + 2
            itl = last $ i1:is
            constrlen = (len `div` 2) * 2
            empty' = empty{ _jointType = JT.singleton s0 s0 }
            ci = CI i0 s0 len itl s0

        fromStream_0 (itl,s0) ss'' $ m & at (s0,s0) . non empty' %~
          (symCounts %~ Counts . IM.insertWith (+) s0 constrlen . fromCounts)
          . (byHead %~ IM.insertWithKey err' i0 ci)
          . (byTail %~ IM.insertWithKey err' itl ci)
  where
    err' :: (Show k, Show v0, Show v1) => k -> v0 -> v1 -> a
    err' = err . ("fromStream: collision: " ++) . show .:. (,,)
{-# INLINE fromStream_0 #-}

-------------
-- METHODS --
-------------

-- | Delete a CI which is part of set from the set. Symbol counts will
-- be messed up if the CI is not member of the of set. Doesn't modify
-- the joint type.
deleteExisting :: PrimMonad m => Doubly (PrimState m) -> CI -> CIs -> m CIs
deleteExisting _ (CI hd shd 2 tl stl) (CIs jt (Counts ns) bhd btl) = pure $
  CIs{ _jointType = jt
     , _symCounts = Counts $
                    IM.update (nothingIf (== 0) . (+(-1))) shd $
                    IM.update (nothingIf (== 0) . (+(-1))) stl ns
     , _byHead = IM.delete hd bhd
     , _byTail = IM.delete tl btl }

deleteExisting dly ci@(CI hd _ _ tl _) (CIs jt ns bhd btl) = do
  ndns <- CI.symCounts dly ci
  return $ CIs{ _jointType = jt
              , _symCounts = ns ~~ ndns
              , _byHead = IM.delete hd bhd
              , _byTail = IM.delete tl btl }

-- | Insert a CI which is not present, nor overlapping with any interval
-- (including point contact, or end-to-end-touching) in the
-- set. Invariants break if the condition doesn't hold. Doesn't modify
-- the joint type.
insertDisjoint :: PrimMonad m => Doubly (PrimState m) -> CI -> CIs -> m CIs
insertDisjoint _ ci@(CI hd shd 2 tl stl) (CIs jt (Counts ns) bhd btl) = pure $
  CIs{ _jointType = jt
     , _symCounts = Counts $
                    IM.insertWith (+) shd 1 $
                    IM.insertWith (+) stl 1 ns
     , _byHead = IM.insert hd ci bhd
     , _byTail = IM.insert tl ci btl }

insertDisjoint dly ci@(CI hd _ _ tl _) (CIs jt ns bhd btl) = do
  dns <- CI.symCounts dly ci
  return $ CIs{ _jointType = jt
              , _symCounts = ns <> dns
              , _byHead = IM.insert hd ci bhd
              , _byTail = IM.insert tl ci btl }

err :: String -> a
err = error . ("ConstrIntervals." ++)

-----------
-- DEBUG --
-----------

-- PURE --
-- | Pure version of checkIntegrityM, doesn't check against a string.
checkIntegrity :: CIs -> a -> a
checkIntegrity cis@(CIs _ (Counts ns) bhd btl)
  | odd (sum ns) = err' $ "sum of counts is odd: " ++ show ns
  | bhdCIs /= btlCIs =
      err' $ "byHead and byTail don't contain the same CI's: " ++ show (bhd,btl)
  | not (and (IM.intersectionWith (<=) minCounts ns)) =
      err' $ "recorded symbol counts impossibly low: "
      ++ show ((cisL,ns),minCounts)
  | otherwise = checkIntervalsAgainstType cis
  where
    err' = err . ("checkIntegrity: " ++)
    bhdCIs = L.sort $ IM.elems bhd
    btlCIs = L.sort $ IM.elems btl
    cisL = bhdCIs
    minCounts = L.foldl' (\m s -> IM.insertWith (+) s (1::Int) m) IM.empty $
                foldr (\(CI _ shd len _ stl) l ->
                         if even len then shd:stl:l else shd:l) [] cisL

checkIntegrityId :: CIs -> CIs
checkIntegrityId cis = checkIntegrity cis cis

checkIntegrity_ :: Monad m => CIs -> m ()
checkIntegrity_ cis = checkIntegrity cis $ return ()

checkIntervalsAgainstType :: CIs -> a -> a
checkIntervalsAgainstType (CIs jt _ bhd _) = foldr (.) id $
  (<$> IM.elems bhd) $ \ci@(CI _ shd _ _ stl) ->
                 if JT.member jt shd stl then id
                 else err $ "checkIntervalsAgainstType: edges of interval "
                      ++ show ci ++ " don't fit in type " ++ show jt

-- MONADIC --
checkIntegrityM :: PrimMonad m => Doubly (PrimState m) -> CIs -> m ()
checkIntegrityM dly cis = checkIntervalsIntegrity dly cis
                          >> checkJointsAgainstType dly cis
-- where --

-- | Don't check against type, so this can be used before/after manual
-- editing of the interval set before/after updating the type
checkIntervalsIntegrity :: PrimMonad m => Doubly (PrimState m) -> CIs -> m ()
checkIntervalsIntegrity dly (CIs _ (Counts ns) bhd btl)
  | odd (sum ns) = err' $ "sum of counts is odd: " ++ show ns
  | bhdCIs /= btlCIs =
      err' $ "byHead and byTail don't contain the same CI's: " ++ show (bhd,btl)
  | otherwise = do
      Counts ns_verif <- mconcat <$> mapM (CI.symCounts dly) cisL
      when (ns /= ns_verif) $
        err' $ "sym counts don't match extension's (got, verif): "
        ++ pShow ( IM.mergeWithKey (\_ a b -> if a == b then Nothing else
                                               Just (Just a, Just b))
                  (fmap $ (, Nothing) . Just)
                  (fmap $ (Nothing, ) . Just)
                  ns ns_verif )
  where
    err' = err . ("checkIntegrity: " ++)
    bhdCIs = L.sort $ IM.elems bhd
    btlCIs = L.sort $ IM.elems btl
    cisL = bhdCIs

-- | Check against the type
checkJointsAgainstType :: PrimMonad m => Doubly (PrimState m) -> CIs -> m ()
checkJointsAgainstType dly (CIs jt _ bhd _) = do
  (s0s, s1s) <- unzip . concat <$> mapM (CI.jointExtension dly) (IM.elems bhd)
  let jt_verif = JT.fromLists s0s s1s
  when (jt /= jt_verif) $
    err $ "checkJointsAgainstType: type doesn't correspond to member joints:"
    ++ "\nis:\n" ++ show jt ++ "\nshould be:\n" ++ show jt_verif ++ "\n"

-- BOOLEAN --
-- | Errorless version of @checkIntegrity@
valid :: PrimMonad m => Doubly (PrimState m) -> CIs -> m Bool
valid dly (CIs jt (Counts ns) bhd btl) = do
  (s0s, s1s) <- unzip . concat <$> mapM (CI.jointExtension dly) cisL
  let jt_verif = JT.fromLists s0s s1s
  Counts ns_verif <- mconcat <$> mapM (CI.symCounts dly) cisL
  return $ even (sum ns)
    && bhdCIs == btlCIs && jt == jt_verif && ns == ns_verif
  where
    bhdCIs = L.sort $ IM.elems bhd
    btlCIs = L.sort $ IM.elems btl
    cisL = bhdCIs
