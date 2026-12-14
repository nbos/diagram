{-# LANGUAGE ScopedTypeVariables, RankNTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE InstanceSigs #-}

module Diagram.JointType.Evolution.Correction
  (module Diagram.JointType.Evolution.Correction) where

import Prelude hiding (init)

import Control.Monad
import Control.Monad.State.Strict

import Data.Functor
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty(..),(<|))
import qualified Data.List.NonEmpty as NE

import qualified Data.Set as S
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import qualified Data.IntMap.Strict as IM

import Diagram.Counts
import Diagram.String
import Diagram.Primitive

import qualified Diagram.Doubly as D
import Diagram.ConstrInterval(CI(..),Len)
import qualified Diagram.ConstrInterval as CI

import Diagram.JointType.Evolution.Mutation (Mutation(..))
import Diagram.JointType.Evolution.TypeState (TypeState)
import qualified Diagram.JointType.Evolution.TypeState as TS

import Diagram.Util

-- Here we compute, for a pair of constructive intervals (CIs), the
-- difference between the symbol counts of their join and the sum of
-- their symbol counts. Each available mutation corresponding to a CIs,
-- for Add mutations, the type state starts as one of the disjuncts and
-- will mutate into the join, whereas for Del mutations, the type state
-- starts as the join and will mutate into one of the disjuncts. For the
-- CIs of the current joint type, we can produce the set of corrections
-- for all available mutations on a single pass over each member CI,
-- using a reference to the string.

---------
-- Cor --
---------

newtype Cor = Cor {
  unCor :: Map Mutation Counts
  } deriving (Show,Eq,Ord)

instance Semigroup Cor where
  (<>) :: Cor -> Cor -> Cor
  Cor m <> Cor m' = Cor $ M.mergeWithKey comb id id m m'
    where comb _ a b | res == mempty = Nothing
                     | otherwise = Just res
            where res = a <> b

instance Monoid Cor where
  mempty :: Cor
  mempty = Cor M.empty

instance Group Cor where
  invert :: Cor -> Cor
  invert = Cor . fmap invert . unCor

  (~~) :: Cor -> Cor -> Cor
  Cor m ~~ Cor m' = Cor $ M.mergeWithKey comb id (fmap invert) m m'
    where comb _ a b | res == mempty = Nothing
                     | otherwise = Just res
            where res = a ~~ b

  pow :: Integral x => Cor -> x -> Cor
  pow (Cor m) n = Cor $ fmap (flip pow n) m

empty :: Cor
empty = mempty

------------------
-- ENTRY POINTS --
------------------

onAllMuts :: PrimMonad m =>
  Doubly (PrimState m) -> TypeState (PrimState m) -> CI -> m Cor
onAllMuts dly tst ci = do
  onAdd <- onAddMuts dly (TS.member tst) (TS.addMutOf tst) ci
  onDel <- onDelMuts dly (TS.delMutsOf tst) ci
  return $ onAdd <> onDel

-- | Where a set of CIs (subs :: [CI]) inhabiting a JointType (sub_tst
-- :: TypeState) join with neighboring CIs (muts :: [CI]) inhabiting a
-- complement type makes a super CI (super :: CI) inhabiting a
-- super-type (sup_tst :: TypeState), return the difference to be added
-- to Corrections by going from the subs type state to the super type
-- state (i.e. the differences `supCor - subCor`) by adding the implied
-- complement to the JointType. Cancels chains if one of the
deltaOnAllMuts :: forall m. PrimMonad m => Doubly (PrimState m) ->
  (CI, TypeState (PrimState m)) -> ([CI], TypeState (PrimState m)) -> m Cor
deltaOnAllMuts dly (supCI, supTS) (subCIs, subTS) = do
  -- traceM ""
  -- traceM $ "subs: " ++ pShow subCIs
  -- traceM $ "sup:  " ++ pShow supCI

  -- Del Cor --
  supDelCor <- onDelMuts dly (delMutsOf supTS subTS) supCI
  -- traceShowM ("supDelCor", supDelCor)
  subDelCor <- forM subCIs $ onDelMuts dly (delMutsOf subTS supTS)
  -- traceShowM ("subDelCor", subDelCor)
  let delCorDelta = supDelCor ~~ (mconcat subDelCor)

  -- Add Cor --
  (mSupAddChains, inters) <- composeAddsSub dly memSup supAddMuts notInMut supCI
  -- traceM $ "mSuperAddChains: " ++ pShow mSupAddChains
  -- traceM $ "inters: " ++ pShow inters
  mutsSupAddCor <- case mSupAddChains of
    Nothing -> onSupAddMuts supCI
    Just supAddChains -> return $ mconcat (uc fromAddChain <$> supAddChains)
  -- traceShowM ("mutsSupAddCor", mutsSupAddCor)
  intersSupAddCor <- fmap mconcat $ forM inters $ \(mu,ci) ->
    onSupAddMuts ci <&> (Cor . (`M.restrictKeys` S.singleton mu) . unCor)
  -- traceM $ "intersSupAddCor: " ++ pShow intersSupAddCor
  let supAddCor = mutsSupAddCor <> intersSupAddCor
  -- traceShowM ("supAddCor", supAddCor)
  subAddCor <- mconcat <$> forM subCIs onSubAddMuts
  -- traceShowM ("subAddCor", subAddCor)
  intersSubAddCor <- fmap mconcat $ forM inters $ \(mu,ci) ->
    onSubAddMuts ci <&> (Cor . (`M.restrictKeys` S.singleton mu) . unCor)
  -- traceM $ "intersSubAddCor: " ++ pShow intersSubAddCor
  let addCorDelta = supAddCor ~~ (subAddCor <> intersSubAddCor)
  return $ addCorDelta <> delCorDelta
  where
    memSup = TS.member supTS
    memSub = TS.member subTS
    supAddMuts = addMutOf supTS subTS
    subAddMuts = addMutOf subTS supTS
    onSupAddMuts = onAddMuts dly memSup supAddMuts
    onSubAddMuts = onAddMuts dly memSub subAddMuts

    -- `inMut` would have different membership between `sup` and `sub`,
    -- so `notInMut` has same membership, i.e. `(==)`. This is subCond.
    notInMut s0 s1 = liftA2 (==) (TS.member subTS s0 s1)
                                 (TS.member supTS s0 s1)

    -- Returns the add-mutation of a given joint in a given TypeState,
    -- if it exists, otherwise Nothing. This will filter out any moved
    -- muts (all joints) and the joints for which mut flipped
    addMutOf :: TypeState (PrimState m) -> TypeState (PrimState m) ->
                Sym -> Sym -> m (Maybe Mutation)
    addMutOf ts otherTS s0 s1 = (TS.addMutOf ts s0 s1 >>=) $ \case
      Just mut -> (TS.member otherTS s0 s1 >>=) $ \case
        -- `addMutOf` always called on a joint we know is OUT of the
        -- type, but that guarantee doesn't hold for `otherTS`, so we
        -- check. TODO: vectorize membership in TS
        False -> (<$> TS.addMutOf otherTS s0 s1) $ \case
          Just mut' | mut == mut' -> Just mut
          _else -> Nothing -- i.e. (>>= nothingIf (/= mut))
        True -> return Nothing
      Nothing -> return Nothing

    -- same as above `addMutOf`, but for del-mutations
    delMutsOf :: TypeState (PrimState m) -> TypeState (PrimState m) ->
                 Sym -> Sym -> m [Mutation]
    delMutsOf ts otherTS s0 s1 = do
      muts  <- TS.delMutsOf ts s0 s1
      if null muts then return [] else (TS.member otherTS s0 s1 >>=) $ \case
        False -> return []
        True -> do -- still mem, check if muts are still valid
          muts' <- TS.delMutsOf otherTS s0 s1
          return [ mut | mut <- muts, mut `elem` muts' ] -- TODO: optimize?

----------------------
-- ON ADD MUTATIONS --
----------------------

-- | Corrections on add-muts regarding all chains of a given CI,
-- injective, with no `sub` predicate.
onAddMuts :: PrimMonad m => Doubly (PrimState m) ->
  (Sym -> Sym -> m Bool) -> (Sym -> Sym -> m (Maybe Mutation)) -> CI -> m Cor
onAddMuts = fmap (mconcat . fmap (uc fromAddChain)) .:: composeAdds

-- WHERE --

-- | Given a non-empty list of overlapping/connecting intervals brought
-- together by an Add-mutation, alternating [in-]add-in-add-etc., return
-- the appropriate correction on the mut's CIs' sym counts as a
-- singleton of the given mutation, which is assumed to be the
-- Add-mutation bringing together the sequence of intervals, although
-- this is not checked. Correction values are signed in order to be
-- added to the mut's CIs' counts *before* they are added/subtracted
-- from the type's or string's counts.
fromAddChain :: Mutation -> NonEmpty CI -> Cor
fromAddChain mut cis | cor == mempty = mempty
                     | otherwise = Cor $ M.singleton mut cor
  where cor = fromAddChain_ cis

-- | Fundamental correction calculation on a set of successive
-- (colliding) CIs, alternating between two disjoint types
fromAddChain_ :: NonEmpty CI -> Counts
fromAddChain_ cis = Counts $ clean $ flip execState IM.empty $ do
  forM_ (NE.init cis) $ \(CI _ _ len _ stl) ->
    when (even len) $ modify $ IM.insertWith (+) stl (-1)
  when (d /= 0) $ modify $ IM.insertWith (+) tailSym d
  where
    clean = IM.filter (/= 0)
    CI _ _ oldLen _ tailSym = NE.last cis
    newLen = sum (_ciLength <$> cis) -- constituents lengths
             - (length cis - 1) -- overlaps
    d = fromEnum (even newLen) - fromEnum (even oldLen)

-- TODO: factor/optimize case order
-- | Grab the maximal [in-]add-in-add-etc. chains surrounding a given
-- in-CI, both the left and right ones (if they differ in their
-- mutation, otherwise they are returned as one) if there are no
-- in-intervals to the left of the given in-CI which have a joint not
-- satisfying the `subCond` predicate (basically, if there is a non-sub
-- interval to the left, the chain is cancelled (doesn't show in the
-- returned list) to be canonically returned by the leftmost non-sub
-- in-CI when applied to this function).
--
-- Returns `Nothing` iff there is at least one in-CI to the left of the
-- given CI, which satisfies `subCond`, separated by an out-interval of
-- a single valid mutation, as they are.
--
-- Returns (snd) all (both left and right) in-intervals that satisfy
-- `subCond` and don't connect to/touch a non-sub in-intervals
-- (i.e. "inters") inside non-cancelled chains, with the connecting mut.
--
-- Obervation: Subs returned (injective) by left-most non-sub memCI, but
-- Mut-CI chains are returned (injective) by the left-most memCI,
-- including sub
composeAddsSub :: PrimMonad m => Doubly (PrimState m) ->
  (Sym -> Sym -> m Bool) -> (Sym -> Sym -> m (Maybe Mutation)) ->
  (Sym -> Sym -> m Bool) -> CI -> m ( Maybe [(Mutation, NonEmpty CI)]
                                    , [(Mutation, CI)] )
composeAddsSub dly member addMutOf subCond ci = (<$> results) $ \case
  (Nothing, Nothing)           -> (Just [], [])
  (Just (_, Nothing), Nothing) -> (Just [], [])
  (Nothing, Just (addMut, nexts, rsubs)) -> ( Just [(addMut, ci <| nexts)]
                                            , (addMut,) <$> rsubs )

  (Just (addMut, Just (prvs, lsubs)), Nothing)
    | null lsubs -> (Just [(addMut, prvs <> (ci:|[]))], []) -- null []
    | otherwise  -> (Nothing, (addMut,) <$> lsubs) -- signal non-canon

  (Just (addMut, Nothing), Just (addMut', nexts, rsubs))
    | addMut == addMut' -> (Just [], []) -- cancels fwd
    | otherwise -> (Just [(addMut', ci <| nexts)], (addMut',) <$> rsubs)

  (Just (addMut, Just (prvs, lsubs)), Just (addMut', nexts, rsubs))
    | not (null lsubs) -> (Nothing, ((addMut,) <$> lsubs)
                                    ++ ((addMut',) <$> rsubs)) -- signal non-canon
    | addMut == addMut' ->
        ( Just [(addMut, prvs <> (ci <| nexts))] -- join
        , (addMut',) <$> rsubs ) -- (null lsubs)
    | otherwise ->
        ( Just [ (addMut, prvs <> (ci:|[])), (addMut', ci <| nexts) ]
        , (addMut',) <$> rsubs ) -- (null lsubs)
  where
    prevCIs = prevMutCIsSub dly member addMutOf subCond ci
    nextCIs = nextMutCIs    dly member addMutOf subCond ci
    results = liftA2 (,) prevCIs nextCIs

-- | Return each etc-add-in-add-in-etc-chain the given in-CI is the
-- canonical (read: first) in-CI of. (TODO: optimize case order)
composeAdds :: PrimMonad m => Doubly (PrimState m) -> (Sym -> Sym -> m Bool) ->
  (Sym -> Sym -> m (Maybe Mutation)) -> CI -> m [(Mutation, NonEmpty CI)]
composeAdds dly member addMutOf ci = (<$> liftA2 (,) prevCIs nextCIs) $ \case
  (Nothing, Nothing) -> []
  (Just (_, Nothing), Nothing) -> []
  (Nothing, Just (addMut, nexts, _empty)) -> [(addMut, ci <| nexts)]
  (Just (addMut, Just prv), Nothing) -> [(addMut, prv:|[ci])]
  (Just (addMut, Nothing), Just (addMut', nexts, _))
    | addMut == addMut' -> [] -- cancels fwd
    | otherwise -> [ (addMut', ci <| nexts) ]
  (Just (addMut, Just prv), Just (addMut', nexts, _))
    | addMut == addMut' -> [(addMut, prv <| ci <| nexts)] -- join
    | otherwise -> [ (addMut, prv:|[ci])
                   , (addMut', ci <| nexts) ]
  where
    prevCIs = prevMutCI  dly member addMutOf ci
    nextCIs = nextMutCIs dly member addMutOf subCond ci
      where subCond _ _ = return False -- don't gather subs

-- WHERE --

-- | Return the etc-in-out-in-out chain (and the add-mutation that would
-- switch all returned out-intervals' membership) immediately preceding
-- the given in-interval, in the string's left-to-right order (therefore
-- always ending in an out-interval immediately preceeding the given
-- interval), only if no in-CI contains a joint failing the given
-- `subCond` preidcate.
--
-- Returns `Nothing` if there is no joint immediately preceeding the
-- given interval or if there is no add-mutation that would switch it.
--
-- Within the pair, returns `Nothing` if an in-joint fails the `subCond`
-- (injectivity) or if the mut of a mut-joint is returned as `Left` (is
-- a moved joint). Otherwise, returns the chain as a NonEmpty and the
-- interspersed set of sub-intervals as a (possibly empty) list.
--
-- The `sub` condition is assumed to hold only joints which are members
-- of the state's type (hence "sub"): it's only checked once a joint has
-- been found to be within the state's type.
prevMutCIsSub :: forall m. PrimMonad m => Doubly (PrimState m) ->
  (Sym -> Sym -> m Bool) -> (Sym -> Sym -> m (Maybe Mutation)) ->
  (Sym -> Sym -> m Bool) -> CI -> m (Maybe (Mutation, Maybe (NonEmpty CI, [CI])))
prevMutCIsSub dly member addMutOf subCond ci0 = (prev0 >>=) $ \case
  Nothing -> return Nothing -- no prev symbol/interval
  Just (phd0,sphd0) -> (addMutOf sphd0 shd0 >>=) $ \case
    Nothing -> return Nothing -- no mut
    Just addMut -> let mkCI hd shd len = CI hd shd len hd0 shd0
                   in Just . (addMut,) <$> goOut [] [] mkCI phd0 sphd0 2
      where
        goOut :: [CI] -> [CI] -> (Index -> Sym -> Len -> CI) ->
                 Index -> Sym -> Len -> m (Maybe (NonEmpty CI, [CI]))
        goOut acc subs mkCI = go where
          go hd shd !len = (D.prev dly hd >>=) $ \case
            Nothing -> return res -- hit start, end
            Just (phd,sphd) -> (member sphd shd >>=) $ \case
              True -> (subCond sphd shd >>=) $ \case
                True -> let mkCI' hd' shd' len' = CI hd' shd' len' hd shd
                        in goSub (ci:acc) subs mkCI' phd sphd 2 -- sub: switch
                False -> return Nothing -- not first of a chain, cancel
              False -> (addMutOf sphd shd >>=) $ \case
                Just addMut' | addMut' == addMut -> -- continue
                                 go phd sphd (len+1)
                _else -> return res -- end of interval
            where
              ci = mkCI hd shd len
              res = Just (ci:|acc, subs)

        goSub :: [CI] -> [CI] -> (Index -> Sym -> Len -> CI) ->
                 Index -> Sym -> Len -> m (Maybe (NonEmpty CI, [CI]))
        goSub acc subs mkCI = go where
          go hd shd !len = (D.prev dly hd >>=) $ \case
            Nothing -> return res -- hit start, end
            Just (phd,sphd) -> (member sphd shd >>=) $ \case
              True -> (subCond sphd shd >>=) $ \case
                True -> go phd sphd (len+1)
                False -> return Nothing -- not first of a chain, cancel
              False -> (addMutOf sphd shd >>=) $ \case
                Just addMut'
                  | addMut' == addMut -> -- switch
                      let mkCI' hd' shd' len' = CI hd' shd' len' hd shd
                      in goOut (ci:acc) (ci:subs) mkCI' phd sphd 2
                _else -> return res -- end
            where
              ci = mkCI hd shd len
              res = Just (ci:|acc, ci:subs)
  where
    (CI hd0 shd0 _ _ _) = ci0
    prev0 = D.prev dly hd0

-- | Return the CI immediately preceeding the given CI and the
-- Add-mutation that would include it in the type, if there is such a
-- mutation. Returns Nothing inside the pair if there is another in-CI
-- immediately before that mutCI (signals cancel, for injectivity).
prevMutCI :: forall m. PrimMonad m => Doubly (PrimState m) ->
  (Sym -> Sym -> m Bool) -> (Sym -> Sym -> m (Maybe Mutation)) -> CI ->
  m (Maybe (Mutation, Maybe CI))
prevMutCI dly member addMutOf (CI hd0 shd0 _ _ _) = (D.prev dly hd0 >>=) $ \case
  Nothing -> return Nothing -- no prev symbol/interval
  Just (phd0,sphd0) -> (addMutOf sphd0 shd0 >>=) $ \case
    Nothing -> return Nothing -- no mut
    Just addMut -> Just . (addMut,) <$> go phd0 sphd0 2
      where
        go hd shd !len = (D.prev dly hd >>=) $ \case
          Nothing -> return $ Just ci -- hit start, end
          Just (phd,sphd) -> (member sphd shd >>=) $ \case
            True -> return Nothing -- not first of a chain, cancel
            False -> (addMutOf sphd shd >>=) $ \case
              Just addMut' | addMut' == addMut -> go phd sphd (len+1)
              _else -> return $ Just ci -- end of interval
          where
            ci = CI hd shd len hd0 shd0

-- -                     Mutation (returned)
-- -                             |
-- -                     +-------+-----+
-- -                     '             '
-- -                 +--mut'---+   +--mut'--+
-- - +----superCI----+--+   +--+---+--+   +-+----superCI'----+
-- - |               |  |   |  |   |  |   | |                |
-- - |  +---sub---+  +--+---+--+   +--+---|-+  +---mut---+   |
-- - +--+--+   +--+-----+   |         |   +----+-+   +---+---+
-- - |  +--+---+--+     |   |  (in)   |   |    +-+---+---+   |
-- - +-mut-+   +---mut--+   |  inter  |   +-sub--+   +--sub--+
-- - |                  |   |         |   |                  |
-- - +------------(in)--+   +--sub'---+   +---(in)-----------+
-- -
-- - input: superCI :: CI
-- -
-- - in-CIs (TypeState): superCI, inter, superCI'
-- - subCond: rem, inter, sub, sub
-- - out-CIs: mut', mut'
-- -
-- - output: ( mut' :: Mutation
-- -         , mut' :| [inter, mut', superCI'] :: NonEmpty CI
-- -         , [inter] :: [CI] )

-- | Given a reference string, joint type and an in-CI, return the
-- longest sequence immediately following the CI of alternating
-- out-in-out-etc. intervals where all the out-intervals would get their
-- membership flipped (i.e. included) by a same add-mutation, which is
-- also returned.
--
-- Returns `Nothing` (outer) if end of string or if the following joint
-- does not have an add-mutation.
--
-- Otherwise, returns the add-mutation, non-empty alternating sequence,
-- and sub-intervals from that sequence's in-intervals that satisfy the
-- given `subCond` predicate if they don't make contact with an in-CI
-- (i.e. if they wouldn't be part of any superCI)
--
-- Returns `Nothing` (inner) if one of the mut-joints returns an add-mut
-- as `Left`.
nextMutCIs :: forall m. PrimMonad m => Doubly (PrimState m) ->
  (Sym -> Sym -> m Bool) -> (Sym -> Sym -> m (Maybe Mutation)) ->
  (Sym -> Sym -> m Bool) -> CI -> m (Maybe (Mutation, NonEmpty CI, [CI]))
nextMutCIs dly member addMutOf subCond (CI _ _ _ i0 s0) = (next0 >>=) $ \case
  Nothing -> return Nothing -- hit end
  Just (i1,s1) -> (addMutOf s0 s1 >>=) $ \case
    Nothing -> return Nothing -- no add-mutation
    Just addMut -> Just . uc (addMut,,) <$> goOut [] [] (CI i0 s0) 2 i1 s1
      where
        goOut :: [CI] -> [CI] -> (Len -> Index -> Sym -> CI) ->
                 Len -> Index -> Sym -> m (NonEmpty CI, [CI])
        goOut acc subs mkCI = go where
          go !len tl stl = (D.next dly tl >>=) $ \case
            Nothing -> return res -- hit end of string
            Just (ntl,sntl) -> (member stl sntl >>=) $ \case
              True -> (subCond stl sntl >>=) $ \case -- switch
                True -> goSub False (ci:acc) subs mkCI' mkCI' 2 2 ntl sntl
                False -> goIn (ci:acc) subs mkCI' 2 ntl sntl -- switch
              False -> (addMutOf stl sntl >>=) $ \case
                Just addMut' | addMut' == addMut ->
                                 go (len+1) ntl sntl -- keep going
                _else -> return res -- end of intervals
            where
              ci = mkCI len tl stl
              mkCI' = CI tl stl
              res = (NE.reverse (ci:|acc), reverse subs)

        -- in && not sub --
        goIn :: [CI] -> [CI] -> (Len -> Index -> Sym -> CI) ->
                Len -> Index -> Sym -> m (NonEmpty CI, [CI])
        goIn acc subs mkCI = go where
          go !len tl stl = (D.next dly tl >>=) $ \case
            Nothing -> return res -- hit end of string
            Just (ntl,sntl) -> (member stl sntl >>=) $ \case
              True -> (subCond stl sntl >>=) $ \case
                True -> goSub True acc subs mkCI mkCI' (len+1) 2 ntl sntl
                False -> go (len+1) ntl sntl -- keep going
              False -> (addMutOf stl sntl >>=) $ \case
                Just addMut' | addMut' == addMut ->
                                 goOut (ci:acc) subs mkCI' 2 ntl sntl -- switch
                _else -> return res -- end of intervals
            where
              ci = mkCI len tl stl
              mkCI' = CI tl stl
              res = (NE.reverse (ci:|acc), reverse subs)

        -- in && sub -- both inter (fromIn == False) and sub super (" == True)
        goSub :: Bool -> [CI] -> [CI] -> (Len -> Index -> Sym -> CI) ->
                 (Len -> Index -> Sym -> CI) -> Len -> Len ->
                 Index -> Sym -> m (NonEmpty CI, [CI])
        goSub fromIn acc subs mkCI mkSub = go where
          go !len !subLen tl stl = (D.next dly tl >>=) $ \case
            Nothing -> return res -- hit end of string
            Just (ntl,sntl) -> (member stl sntl >>=) $ \case
              True -> (subCond stl sntl >>=) $ \case
                True -> go (len+1) (subLen+1) ntl sntl -- keep going
                False -> -- sub is not inter-, don't cons
                  goIn acc subs mkCI (len+1) ntl sntl
              False -> (addMutOf stl sntl >>=) $ \case
                Just addMut'
                  | addMut' == addMut -> -- switch
                      goOut (ci:acc) subs' (CI tl stl) 2 ntl sntl
                _else -> return res -- end of intervals
            where
              ci = mkCI len tl stl
              subs' | fromIn = subs
                    | otherwise = mkSub subLen tl stl : subs
              res = (NE.reverse (ci:|acc), reverse subs')
  where
    next0 = D.next dly i0

----------------------
-- ON DEL MUTATIONS --
----------------------

-- | Given a constructive interval of the joint type (in), count all the
-- differences in symbol counts between the symCounts of the CIs for all
-- joints removed by the same del-mutation and and the real difference
-- in symCounts from applying those mutations. Correction values are
-- signed in order to be added to the del-mut's CIs' counts *before*
-- they are added/subtracted from the string's or type's counts.
onDelMuts :: PrimMonad m => Doubly (PrimState m) ->
             (Sym -> Sym -> m [Mutation]) -> CI -> m Cor
onDelMuts _ _ (CI _ _ 2 _ _) = return mempty
onDelMuts dly delMutsOf supCI@(CI _ _ supLen supTl supStl) = do
  Cor
    . M.filter (not . (mempty ==)) -- clean
    . fmap (Counts . IM.filter (/= 0)
            . fromCounts . go) -- go computes the Cor given grouped delCIs
    . M.fromListWith (<>) . reverse -- reverse preserves order through (<>)
    . ffmap NE.singleton -- (Mut, (Phase, CI)) -> (Mut, NonEmpty (Phase, CI))
    <$> decomposeIn dly delMutsOf supCI -- decomposeIn assigns del muts to CIs
  where
    supLenEven = even supLen
    go :: NonEmpty (Bool, CI) -> Counts
    go = flip execState mempty . go_ False
      where -- False == 0 == aligned with supCI
        go_ :: Bool -> NonEmpty (Bool, CI) -> State Counts ()
        go_ prevRemPhase ((hp, CI _ shd len tl stl) :| rest) = do
          let outOfPhase = prevRemPhase /= hp
          -- out of phase with rem means (phd,hd) (which is in phase)
          -- will still be constr after del mut; means hd will still be
          -- constr. so shd's count will not get docked by the mut
          when outOfPhase $ dec shd -- hd
          case rest of
            next:rest' ->
              when lenEven (dec stl)
              >> go_ nextRemPhase (next:|rest')

            _ | tl == supTl ->
                  let d = fromEnum supLenEven - fromEnum lenEven
                  in when (d /= 0) $ inc_ d stl

              | otherwise -> do -- a rem follows
                  when lenEven $ dec stl
                  let supTlSwitchedPhase = nextRemPhase
                  when supTlSwitchedPhase $
                    if supLenEven then inc supStl -- constr. -> non
                    else dec supStl -- non-constr. -> constr.
          where
            lenEven = even len -- means tl is constr.
            nextRemPhase =  -- | even len   = not hp
              lenEven /= hp -- | othwerwise = hp

    -- decrement: every symbol that is counted in the del CI, but will
    -- still be constr. in the remainder CI
    dec :: Sym -> State Counts ()
    dec = inc_ (-1)
    -- increment: every symbol that is not counted in the del CI,
    -- but still gets its count reduced in the remainder CI
    inc :: Sym -> State Counts ()
    inc = inc_ 1
    inc_ :: Int -> Sym -> State Counts ()
    inc_ d s = modify $ Counts . IM.insertWith (+) s d . fromCounts

-- WHERE --

-- TODO: wouldn't it be simpler to define in terms of the fundamental
-- onAddMut_ :: NonEmpty CI -> IntMap Int ?

type Phase = Bool
-- | Break an in-CI into an ordered (by tail, i.e. by how early they
-- end) list of its segments by del-mutation. Only made for @onDelMuts@
-- (above). For each CI also returns phase (binary) of the head
-- w.r.t. the begining of the given CI, i.e. 0\/False is even\/constr.,
-- 1\/True is odd\/non-constr.
decomposeIn :: forall m. PrimMonad m => Doubly (PrimState m) ->
  (Sym -> Sym -> m [Mutation]) -> CI -> m [(Mutation, (Phase, CI))]
decomposeIn dly delMutsOf ci@(CI hd shd len _ stl)
  | len == 2 = (,(False,ci)) <<$>> delMutsOf shd stl
  | otherwise = go [] False hd shd . drop 1 =<< CI.iSymExtension dly ci
  where
    go mcis _ _ _ [] = return mcis
    go mcis p i0 s0 ((i1,s1):rest) = do
      muts <- delMutsOf s0 s1
      let (alive, ended) = L.partition (flip elem muts . fst) mcis
          started = (, (p, CI i0 s0 2 i1 s1))
                    <$> filter (`notElem` (fst <$> mcis)) muts
          mcis' = (++ started) $ (<<<$>>> alive) $ \c ->
            c{ _ciLength = _ciLength c + 1 -- extend
             , _tailIndex = i1
             , _tailSymbol = s1 }
      (ended ++) <$> go mcis' (not p) i1 s1 rest

err :: [Char] -> a
err = error . ("Correction." ++)
