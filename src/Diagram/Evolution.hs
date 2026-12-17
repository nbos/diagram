{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables, RankNTypes #-}
{-# LANGUAGE TypeApplications, TypeOperators #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
module Diagram.Evolution (module Diagram.Evolution) where

import Prelude hiding (init)

import Control.Monad
import Control.Monad.Extra
import Control.Lens hiding (both,last1,Index,(:>),index)
import Control.Monad.State.Strict

import Data.Maybe
import qualified Data.List as L
import Data.Strict.Tuple (Pair(..),(:!:))
import Data.Strict.Classes (toLazy)

import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.IntSet as IS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector as V

import Streaming
import qualified Streaming.Prelude as S

import Diagram.Sym
import Diagram.Primitive (PrimMonad(..),RealWorld)
import Diagram.Progress
import Diagram.Pretty

import Diagram.Doubly (Doubly)
import qualified Diagram.Doubly.Internal as D
import Diagram.Information (logFact)

import Diagram.Counts
import qualified Diagram.Counts as Ns
import Diagram.Joints (Joints)
import Diagram.JointType (JointType)
import qualified Diagram.JointType as JT
import qualified Diagram.ConstrInterval as CI
import Diagram.ConstrInterval (CI)
import Diagram.ConstrIntervals (CIs(CIs))
import qualified Diagram.ConstrIntervals as CIs
import Diagram.StringState (StringState)
import qualified Diagram.StringState as SS

import Diagram.Evolution.Mutation (Mutation(..), MutType(..))
import qualified Diagram.Evolution.Mutation as Mut
import Diagram.Evolution.Correction (Cor(..))
import qualified Diagram.Evolution.Correction as Cor
import Diagram.Evolution.TypeState (TypeState)
import qualified Diagram.Evolution.TypeState as TS
import Diagram.Evolution.MutEntry (MutEntry(..))
import qualified Diagram.Evolution.MutEntry as ME
import Diagram.Evolution.MutEntry.Update (Update(..))
import qualified Diagram.Evolution.MutEntry.Update as MEU
import Diagram.Evolution.MutBooks (MutBooks)
import qualified Diagram.Evolution.MutBooks as MB
import qualified Diagram.Evolution.Information as Info

import Diagram.Util

--------------------
-- STATE OF A RUN --
--------------------

type EvolutionT m = StateT (EvolutionState (PrimState m)) m
-- | Evolution state of a JointType in a given string
data EvolutionState s = ES
  { _stepNumber :: !Int -- number of steps taken (mutations applied) (debug)
  , _jointCount :: !Int -- nm (total, dnm)
  , _typeCIs    :: !CIs -- current joint type CIs
  , _mutBooks   :: !(MutBooks s) -- indexed mutations
  , _typeState  :: !(TypeState s) -- sym entries :: [(mem, coIn, deps, coOut)]
  , _string     :: !(StringState s) } -- string + info (read only)
makeLenses ''EvolutionState

-- GETTERS --

-- | m
numSymbols :: EvolutionState s -> Int
numSymbols = view $ string.SS.numSymbols

-- | bigN
stringLen :: EvolutionState s -> Int
stringLen = view $ string.SS.stringLen

jointType :: EvolutionState s -> JointType
jointType = view $ typeCIs.CIs.jointType

dims :: EvolutionState s -> (Int, Int)
dims = JT.dims . jointType

-- | vm = sz0 * sz1
variety :: EvolutionState s -> Int
variety = JT.variety . jointType

-- | Compute the difference in information/code length incurred by the
-- introduction of the current joint type (i.e. no further mutation)
getIntroInfo :: EvolutionState s -> Double
getIntroInfo = Info.deltaInfo <$> numSymbols -- m
                              <*> stringLen -- N
                              <*> view jointCount -- nm
                              <*> getCountIntervals -- [(n,n')]
                              <*> dims -- (sz0, sz1)

getCountIntervals :: EvolutionState s -> [(Count,Count)]
getCountIntervals = snd <<$>> getSymCountIntervals

getSymCountIntervals :: EvolutionState s -> [(Sym,(Count,Count))]
getSymCountIntervals = do
  ns <- view $ string.SS.symCounts
  CIs _ (Counts ndns) _ _ <- view typeCIs
  return $ IM.toList $ flip IM.mapWithKey ndns $ \s ndn ->
    let n = ns Ns.! s
        n' = n - ndn
    in seq n' (n,n')

--------------------------
-- EVAL MUTS (READONLY) --
--------------------------

bestMut :: EvolutionState s -> (Double, MutEntry)
bestMut = MB.findMinLoss <$> numSymbols -- m
                         <*> stringLen -- bigN
                         <*> view jointCount -- nm
                         <*> dims -- ab
                         <*> view mutBooks -- books

ddInformation :: EvolutionState s -> MutEntry -> Double
ddInformation st@(ES _ nm memCIs _ _ ss) (ME mut _ ddns dnm _) =
  let m = ss^.SS.numSymbols
      bigN = ss^.SS.stringLen
      ils = getMutCountIntervals st $ fromCounts ddns
      jt = memCIs^.CIs.jointType
  in Info.mutLoss m bigN nm ils (JT.dims jt) mut dnm

-- | Return the updated count-intervals of symbols whose counts are
-- affected by a mut, given the delta-delta-symbol-counts of the mut
getMutCountIntervals :: EvolutionState s -> IntMap Int -> [(Count,Count)]
getMutCountIntervals (ES _ _ (CIs _ (Counts ndns) _ _) _ _ ss) ddns =
  IM.elems $ IM.mergeWithKey (Just .:. f)
  (const IM.empty) (IM.mapWithKey $ flip f 0)
  ndns ddns
  where
    ns = ss^.SS.symCounts
    f s ndn ddn = seq n'' (n',n'')
      where n = ns Ns.! s
            n' = n - ndn
            n'' = n' + ddn

---------------
-- APPLY MUT --
---------------

-- | Apply a mutation, update books.
pushMut :: forall m. (PrimMonad m, MonadIO m) => MutEntry -> EvolutionT m ()
pushMut me@(ME mut _ mutDdns mutDnm _) = do
  stepNumber += 1 -- inc

  -- Application of a Mutation affects other MutEntries in three ways:
  -- (1) the post-intro count of symbols (n') changes, affecting mut
  -- entries' post-application symbol counts (n''), both of which
  -- dnsLoss is a function of; (2) changes to correction terms from the
  -- inclusion/exclusion of the muts CIs, affecting mut entries'
  -- post-application symbol counts (n''); and (3) inclusion/exclusion
  -- of new joints into mut CIs, again affecting count n'' and the
  -- dnsLoss. Diagram.Evolution.MutEntry.Update (MEU) makes the three
  -- into update "entries" to be applied together for each affected
  -- mutation.

  old_tst <- TS.clone =<< use typeState -- clone entire type state
  zoom typeState $ TS.pushMut mut -- [APPLY] on TypeState
  new_tst <- use typeState
  --

  -- (3/3): Joint coverage changes
  (enabledMuts, expiredMuts, movedJoints) <- TS.deltaMutJoints old_tst mut
  -- traceM $ "Enabled muts (insert): " ++ pShow enabledMuts ++ "\n"
  -- traceM $ "Expired muts (delete): " ++ pShow expiredMuts ++ "\n"
  -- traceM $ "Moved (" ++ show typeOfMut ++ "'d) joints: " ++ pShow movedJoints ++ "\n"

  -- DELETE EXPIRED ENTRIES
  zoom mutBooks $ mapM_ MB.delete $ Set.toList expiredMuts
  --

  -- (1/3): Pre-mut symbol count changes (n')
  CIs _ oldTypNdns _ _ <- use typeCIs -- (before getCorDelta modifies)
  ns <- use $ string.SS.symCounts
  let -- movedMuts = enabledMuts `Set.union` expiredMuts
      -- (moved muts no longer returned by Cor.deltaOnAllMuts)
    n'Ils = pushMut_n'Ils ns oldTypNdns mutDdns
    unionIl = M.unionWithKey $ const $ IM.unionWithKey
              (err' . ("duplicate sym count intervals: " ++) . show .:. (,,))
  getAffectedMuts <- mutBooks `uses` MB.affectedMuts

  n'IlsByAffected <- fmap ( fromMaybe M.empty
                          -- maybe M.empty (flip M.withoutKeys movedMuts)
                           . foldTree unionIl ) $
    forM (IM.toList n'Ils) $ \(s, n'Il) ->
    M.fromSet (const $ IM.singleton s n'Il) <$> getAffectedMuts s
  --

  -- (2/3): Correction terms changes
  let movedJointss :: Map Mutation (Set (Sym, Sym))
      movedJointss = flip M.mapWithKey movedJoints $ \mu ss ->
        ( Set.fromDistinctAscList $ Mut.mutJoint mu <$> IS.toAscList ss )

  dly <- use $ string.SS.doubly
  dCor <- typeCIs %%== pushMutCIs dly old_tst new_tst me
          -- <&> (`M.withoutKeys` movedMuts)
  --

  -- MAKE ENTRY UPDATES
  let mkMEU_ nIl dc = MEU nIl dc CIs.empty
      mutEntryUpdates_ = M.mergeWithKey (const $ Just .: mkMEU_)
                         (MEU.fromDCounts <$>) (MEU.fromDCor <$>)
                         n'IlsByAffected (unCor dCor)
  allCIs <- use $ string.SS.jointCIs
  let getCIs = mfoldTree . M.elems . M.restrictKeys allCIs

      mutEntryUpdates = M.mergeWithKey
        (\_ (MEU nIl dcor _) dcis -> Just $ MEU nIl dcor dcis)
        id (fmap MEU.fromDCIs)
        mutEntryUpdates_ (fmap getCIs movedJointss)

  CIs _newTypJT (Counts ndns) _ _ <- use typeCIs
  -- str <- use doubly >>= D.toList
  let n'Of s = maybe n (n-) $ IM.lookup s ndns
        where n = ns Ns.! s

  -- APPLY ENTRY UPDATES
  let mutEntryUpdatesCount = M.size mutEntryUpdates
  pb <- liftIO $ newPB mutEntryUpdatesCount "Updating affected mutation entries"
  let apply :: MutEntry -> Update -> StateT (MutBooks (PrimState m)) m MutEntry
      apply = MEU.apply old_tst typeOfMut new_tst n'Of dly
      update :: MutEntry -> Update -> StateT (MutBooks (PrimState m)) m ()
      update = apply >==> MB.update >=> const (liftIO $ incPB pb)
      -- . ME.validate newTypJT str n'Of

  zoom mutBooks $ forM_ (M.toList mutEntryUpdates) $ \(mu,meu) ->
    gets (MB.lookup mu) >>= flip whenJust (flip update meu)

  -- INSERT NEWLY ENABLED ENTRIES
  let ime@(ME imut _ _ _ _) = ME.recip me
  es <- mapM mkMutEntry $ Set.toList $ Set.delete imut enabledMuts
  zoom mutBooks $ mapM_ MB.insert (ime:es)
  --

  jointCount += mutDnm -- apply delta nm
  -- get >>= validate -- (debug)

  where
    typeOfMut = Mut.typeOfMut mut
    err' = err . ("pushMut: " ++)
{-# SPECIALIZE pushMut :: MutEntry -> EvolutionT IO () #-}

-- WHERE --

-- | Given the string, before and after type states of the given mut as
-- well as the CIs of the type before application of the mut, apply the
-- difference on the type CIs and the delta on Cor of all available
-- mutations (may include erroneous corrections on newly enabled muts
-- (Add case) or newly expired muts (Del case), which need to be
-- computed explicitly anyway, but remember to filter them out)
pushMutCIs :: forall m. (PrimMonad m, MonadIO m) => Doubly (PrimState m) ->
  TypeState (PrimState m) -> TypeState (PrimState m) -> MutEntry -> CIs ->
  m (Cor, CIs)
pushMutCIs dly old_tst new_tst me typCIs =
  fmap toLazy $ S.effects $ flip execStateT st0 $
  distribute $ S.mapM procMutCI $
  withPB mutCIsCount "Applying mutation to type CIs" $
  S.each $ IM.elems mutCIsBhd
  where
    ME mut _ _ _ (CIs _ _ mutCIsBhd _) = me
    (procMutCI, sub_tst, sup_tst) = case Mut.typeOfMut mut of
      Add -> (procAddMutCI, old_tst, new_tst)
      Del -> (procDelMutCI, new_tst, old_tst)

    superCI :: CI -> m (Maybe (Maybe (CI, [CI])))
    superCI = CI.superCI dly memSup memMut
      where memSup = TS.member sup_tst
            memMut = fmap not .: TS.member sub_tst

    getDelta :: CI -> [CI] -> m Cor
    getDelta super subs = Cor.deltaOnAllMuts dly
                          (super, sup_tst) (subs, sub_tst)

    procAddMutCI :: CI -> StateT (Cor :!: CIs) m ()
    procAddMutCI mutCI = (lift (superCI mutCI) >>=) $ flip whenJust $ \case
      Nothing -> do -- super == ci
        (_1 <>=) =<< lift (getDelta mutCI [])
        _2 %== insert1 mutCI
      Just (super, subs) -> do -- super > ci
        (_1 <>=) =<< lift (getDelta super subs)
        _2 %== foldr (>=>) (insert1 super) -- insert after
                           (delete1 <$> subs) -- dels first

    procDelMutCI :: CI -> StateT (Cor :!: CIs) m ()
    procDelMutCI mutCI = (lift (superCI mutCI) >>=) $ flip whenJust $ \case
      Nothing -> do -- super == ci
        (_1 <>=) =<< lift (getDelta mutCI [])
        _2 %== delete1 mutCI
      Just (super, subs) -> do -- super > ci
        (_1 <>=) =<< lift (getDelta super subs)
        _2 %== foldr (<=<) (delete1 super) -- del first
                           (insert1 <$> subs) -- inserts after

    -- we modify the JT here, and do all the insert-deleting in procs
    st0 = mempty :!: cis0
    cis0 = over CIs.jointType (Mut.unsafeApply mut) typCIs

    mutCIsCount = IM.size mutCIsBhd -- TODO: bookkeep?
    insert1 = CIs.insertDisjoint dly
    delete1 = CIs.deleteExisting dly
{-# SPECIALIZE pushMutCIs :: Doubly RealWorld -> TypeState RealWorld ->
                             TypeState RealWorld -> MutEntry -> CIs -> IO (Cor, CIs) #-}


-- | Given a count vector (before intro, `n`), counts of the symbols in
-- the type to be introduced (negative delta on counts, `-dn`), and
-- deltas of sym counts on that type of a mut (delta delta, `ddn`),
-- return the before/after values of delta on counts (n,n') as well as
-- the delta on the dnsLoss that is incured by the change.
pushMut_n'Ils :: Counts -> Counts -> Counts -> IntMap (Count, Count, Double)
pushMut_n'Ils ns (Counts ndns) (Counts ddns) = IM.mergeWithKey col
                                               (const IM.empty) -- ndns only
                                               (IM.mapWithKey newDns)
                                               ndns ddns
  where -- TODO: check if we can batch call ns (now an IntMap)
    col :: Int -> Count -> Count -> Maybe (Count, Count, Double)
    col s ndn ddn = seq dLoss $ Just (old_n', new_n', dLoss)
      where n = ns Ns.! s
            old_n' = n - ndn
            new_n' = old_n' + ddn
            dLoss = logFact new_n' - logFact old_n'

    newDns :: Int -> Count -> (Count, Count, Double)
    newDns s ddn = seq dLoss (old_n', new_n', dLoss)
      where n = ns Ns.! s
            old_n' = n -- dn == 0
            new_n' = old_n' + ddn
            dLoss = logFact new_n' - logFact old_n'
{-# INLINABLE pushMut_n'Ils #-}

mkMutEntry :: PrimMonad m => Mutation -> EvolutionT m MutEntry
mkMutEntry mut = do
  -- traceM $ "Intro'ing mut: " ++ pShow mut
  tst <- use typeState
  allCIs <- use $ string.SS.jointCIs
  mutCIs <- mfoldTree . M.elems . M.intersection allCIs
            <$> TS.jointsOfMut tst mut

  typCIs@(CIs _jt ndns _ _) <- use typeCIs
  -- str <- D.toList =<< use doubly -- (debug)
  ns <- use $ string.SS.symCounts
  cor <- case Mut.typeOfMut mut of
    Add -> return $ snd $ CIs.join_ typCIs mutCIs
    Del -> do
      dly <- use $ string.SS.doubly
      fmap snd $ CIs.difference dly (Just $ TS.member tst)
         Nothing typCIs mutCIs

  let n'Of s = maybe n (n-) $ Ns.lookup s ndns
        where n = ns Ns.! s

  return $ -- ME.validate jt str (n'Of ns ndns) $ -- (debug)
    ME.fromParamsWithCor n'Of mut mutCIs cor
{-# SPECIALIZE mkMutEntry :: Mutation -> EvolutionT IO MutEntry #-}

----------
-- INIT --
----------

-- | Initialize a new EvolutionState with a joint type, but without type
-- joints (compute from scratch)
init :: (PrimMonad m, MonadIO m) => StringState (PrimState m) ->
        JointType -> m (EvolutionState (PrimState m))
init ss jt = init_ ss (jt, memJointCIs)
  where allCIs = ss^.SS.jointCIs
        memJointCIs = M.filterWithKey (const . uc (JT.member jt)) allCIs
{-# INLINABLE init #-}

-- | Re-initialize state with a fresh type-joints pair, re-using the
-- same parameters `m`, `bigN`, the string, counts, and CIs index
reinit :: (PrimMonad m, MonadIO m) => (JointType, Joints CIs) ->
          EvolutionState (PrimState m) -> m (EvolutionState (PrimState m))
reinit (jt, memJointCIs) (ES _ _ _ _ _ ss) = do
  init_ ss (jt, memJointCIs)
{-# INLINABLE reinit #-}

-- | Construct a new EvolutionState given a joint type and its member
-- joints
init_ :: forall m. (PrimMonad m, MonadIO m) => StringState (PrimState m) ->
         (JointType, Joints CIs) -> m (EvolutionState (PrimState m))
init_ ss (jt, memJointCIs) = do
  tst <- TS.init m allJoints jt

  let jointsCount = M.size allCIs
      insertByMut = flip $ uc $ uc $ insertByMutWith tst CIs.join
  cisByMut <- S.foldM_ insertByMut (return M.empty) return $
              withPB jointsCount "Merging CIs by mutation" $
              S.each $ M.toList allCIs

  let memCIsCount = IM.size $ memCIs^.CIs.byHead -- TODO: bookkeep size?
      insertCor ci = (Cor.onAllMuts dly tst ci <&>) . (<>)
  corByMut <- S.foldM_ (flip insertCor) (return mempty) return $
              withPB memCIsCount "Counting all correction terms" $
              S.each $ CIs.toList memCIs

  let es = M.mergeWithKey ( Just -- . ME.validate jt str n'Of
                            .:. ME.fromParamsWithCor n'Of ) -- CIs * cor
        (M.mapWithKey $ -- ME.validate jt str n'Of .:
          ME.fromParams n'Of) -- only CIs
        (M.mapWithKey $ -- note: mergeWithKey can pass empty maps, so map errs
          err' . ("have cor, but CIs missing: " ++) . show .: (,)) -- only cor
        cisByMut (unCor corByMut)

  books <- MB.fromList m $ M.elems es
  return $ ES { _stepNumber = 0
              , _jointCount = nm
              , _typeCIs    = memCIs
              , _mutBooks   = books
              , _typeState  = tst
              , _string     = ss }
  where
    m = ss^.SS.numSymbols
    allCIs = ss^.SS.jointCIs
    dly = ss^.SS.doubly
    ns = ss^.SS.symCounts
    allJoints = M.keys allCIs
    memCIs@(CIs _ (Counts ndns) _ _) = mfoldTree $ M.elems memJointCIs
    n'Of s = maybe n (n-) $ IM.lookup s ndns
      where n = ns Ns.! s
    err' = err . ("init: " ++)

    two_nm = sum ndns
    nm | even two_nm = two_nm `div` 2
       | otherwise = err' $ "expected an even number: " ++ show (two_nm, ndns)
{-# INLINABLE init_ #-}

-- WHERE --

-- | Insert at every mutation of the given joint, given a combining
-- function
insertByMutWith :: forall m a. PrimMonad m => TypeState (PrimState m) ->
  (a -> a -> a) -> Sym -> Sym -> a -> Map Mutation a -> m (Map Mutation a)
insertByMutWith tst f s0 s1 a = (TS.mutsOf tst s0 s1 <&>) . L.foldl' g
  where g :: Map Mutation a -> Mutation -> Map Mutation a
        g m mu = M.insertWith f mu a m
{-# INLINE insertByMutWith #-}

-- | Combine values keyed by joints flipped (in/out) by the same
-- mutation together, given a combining function
joinByMutWith :: forall m a. PrimMonad m => TypeState (PrimState m) ->
                 (a -> a -> a) -> [((Sym,Sym), a)] -> m (Map Mutation a)
joinByMutWith tst f = fmap (M.fromListWith f . concat) . mapM g
  where g :: ((Sym,Sym), a) -> m [(Mutation, a)]
        g ((s0,s1), a) = (,a) <<$>> TS.mutsOf tst s0 s1
{-# INLINE joinByMutWith #-}

-- | joinByMutWith, but monadic, was used for CIs.debug_join
joinByMutWithM :: forall m a. PrimMonad m => TypeState (PrimState m) ->
                  (a -> a -> m a) -> [((Sym,Sym), a)] -> m (Map Mutation a)
joinByMutWithM tst f = (fromListWithM f . concat) <=< mapM g
  where g :: ((Sym,Sym), a) -> m [(Mutation, a)]
        g ((s0,s1), a) = (,a) <<$>> TS.mutsOf tst s0 s1
{-# INLINE joinByMutWithM #-}

-- | Data.Map.fromListWith, but monadic
fromListWithM :: (Ord k, Monad m) => (a -> a -> m a) -> [(k, a)] -> m (Map k a)
fromListWithM f = foldM g M.empty
  where g m (k,v) = M.alterF (comb v) k m
        comb new Nothing    = pure (Just new)
        comb new (Just old) = Just <$> f new old
{-# INLINE fromListWithM #-}

-----------
-- DEBUG --
-----------

validate :: (PrimMonad m, MonadIO m) => EvolutionState (PrimState m) -> m ()
validate (ES _ nm memCIs books tst ss) = do
  st' <- init ss jt
  let ES _ nm' memCIs' books' tst' _ = st'

  unless (nm == nm') $
    err'' "joint counts (total)" (nm, nm')
  return $ validateCIs "Evolution.validate: mismatch in type CIs: "
    memCIs memCIs'

  let TS.TS u0 u1 = tst
  se0s <- V.toList <$> V.freeze u0
  se1s <- V.toList <$> V.freeze u1
  let TS.TS u0' u1' = tst'
  se0s' <- V.toList <$> V.freeze u0'
  se1s' <- V.toList <$> V.freeze u1'
  forM_ (zip [0::Int ..] $ zip se0s se0s') $ \(s, (se0, se0')) ->
    unless (se0 == se0') $
    err'' ("sym entries for " ++ show s ++ " (left)") (se0,se0')
  forM_ (zip [0::Int ..] $ zip se1s se1s') $ \(s, (se1, se1')) ->
    unless (se1 == se1') $
    err'' ("sym entries for " ++ show s ++ " (right)") (se1,se1')

  str <- D.toList $ ss^.SS.doubly
  forM_ (MB.entries books) $
    \(ME mut _ ddns dnm cis@(CIs mutJT _ _ _)) ->
      case MB.lookup mut books' of
        Nothing -> err' ("extra mut entry found: " ++ pShow mut)
        Just (ME _ _ ddns' dnm' cis') -> do
          when (ddns /= ddns') $
            err' $ "fields ddns for mut entry " ++ pShow mut
            ++ "\ndon't check out: " ++ pShow (ddns, ddns')
            ++ "\n\n" ++ pShowStrMut mut mutJT jt str
          when (dnm /= dnm') $
            err' $ "fields dnm for mut entry " ++ pShow mut
            ++ "\ndon't check out: " ++ pShow (dnm, dnm')
            ++ "\n\n" ++ pShowStrMut mut mutJT jt str
          return $ validateCIs
            ("Evolution.validate: mismatch in CIs for mut "
             ++ pShow mut ++ ": ") cis cis'

  forM_ (MB.entries books') $ \(ME mut _ _ _ _) ->
    case MB.lookup mut books of
      Nothing -> err' ("missing mut entry: " ++ pShow mut)
      Just _  -> return ()

  where
    CIs jt _ _ _ = memCIs
    err' = err . ("validate: " ++)
    err'' name vals = err' $ name ++ " don't check out:\n"
                      ++ pShow vals

validateCIs :: String -> CIs -> CIs -> ()
validateCIs msg (CIs jt (Counts ndns) bhd btl) (CIs jt' (Counts ndns') bhd' btl')
  | jt /= jt' = err' "joint types" (jt,jt')
  | ndns /= ndns' = err' "joint counts (individual)" $ imValDiff ndns ndns'
  | bhd /= bhd' = err' "CIs (by head)" $ imKeyDiff bhd bhd'
  | btl /= btl' = err' "CIs (by tail)" $ imKeyDiff btl btl'
  | otherwise = ()
  where
    err' name = err . ((msg ++ name ++ " don't check out: ") ++) . show
    imKeyDiff im im' = (im IM.\\ im', im' IM.\\ im)
    imValDiff im im' = IM.unionWith (+) im (negate <$> im')

err :: String -> a
err = error . ("Evolution." ++)
