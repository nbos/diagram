{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables, RankNTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

module Diagram.JointType.Search (module Diagram.JointType.Search) where

import Prelude hiding (init)
import System.Random (StdGen)
import Control.Monad.Extra
import Control.Monad.State.Strict
import Control.Monad.Trans.Random.Lazy (RandT)
import Control.Lens hiding (both,last1,Index,(:>),index)

import Text.Printf

import Data.Ord
import Data.Text (unpack)
import Data.Word
import Data.Tuple
import Data.Bifunctor
import qualified Data.List as L
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS

import Data.Hashable
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import qualified Data.Vector.Unboxed as U

import Diagram.Counts
import Diagram.String
import Diagram.Primitive (PrimMonad(..))
import Diagram.Information (ilog)
import Diagram.Pretty

import qualified Diagram.UnionType as UT
import Diagram.JointType (JointType(JT))
import qualified Diagram.JointType as JT
import qualified Diagram.JointType.Random as JT

import Diagram.Joints (Joints, Joints2S)
import qualified Diagram.Joints as Jts
import Diagram.ConstrIntervals.Internal (CIs)
import qualified Diagram.ConstrIntervals.Internal as CIs

import Diagram.JointType.Evolution (EvolutionState)
import qualified Diagram.JointType.Evolution as ES
import Diagram.JointType.Evolution.MutEntry (MutEntry(ME))
import qualified Diagram.JointType.Evolution.TypeState as TS

import Diagram.Util

type SearchT m = StateT (SearchState (PrimState m)) m
data SearchState s = SearchState
  { _best        :: !(Double, JointType, CIs)
  , _minima      :: !(Map Double (JointType, Count))
  , _visited     :: !(HashMap JointType (Either Double JointType))
  , _jointsIndex :: !(Joints2S CIs) -- two-way sized index for rand gen
  , _evoState    :: !(EvolutionState s) }
makeLenses ''SearchState

-- GETTERS --

numSymbols :: SearchState s -> Int
numSymbols = evoState `views` ES.numSymbols

allJointCIs :: SearchState s -> (Joints CIs)
allJointCIs = view (evoState.ES.jointCIs)

getBest :: SearchState s -> (Double, JointType)
getBest = minima `views` (fmap fst . M.findMin)

jointType :: SearchState s -> JointType
jointType = evoState `views` ES.jointType

-----------
-- ENTRY --
-----------

-- | Construct a new search state and run hill climbing starting from
-- the empty/bottom type.
init :: (PrimMonad m, MonadIO m) => Int -> Int -> Doubly (PrimState m) ->
        U.Vector Int -> Joints CIs -> m (SearchState (PrimState m))
init m bigN dly ns allCIs =
  SearchState best0 M.empty HM.empty jtx
    <$> ES.init_ m bigN dly ns allCIs (JT.bot, M.empty)
    >>= execStateT hillClimb
  where
    jtx = Jts.sized (Jts.doubleIndex m allCIs)
    loss0 = 2*ilog m -- (positive)
    best0 = (loss0, JT.bot, CIs.empty)

rerun :: (PrimMonad m, MonadIO m) => SearchT (RandT StdGen m) ()
rerun = do (evoState %==) . ES.reinit =<< genRandom
           hillClimbMemo

-- | Generate a random JointType and announce to stdout
genRandom :: (PrimMonad m, MonadIO m) =>
             SearchT (RandT StdGen m) (JointType, Joints CIs)
genRandom = do
  m <- gets numSymbols
  jtx <- use jointsIndex
  res@(jt@(JT u0 u1), _) <- JT.genRandom jtx
  liftIO $ putStrLn $ "Generated random type [" ++ shortHashStr jt ++ "]:"
  liftIO $ putStrLn $ "( 0x" ++ UT.toHex m u0
  liftIO $ putStrLn $ ", 0x" ++ UT.toHex m u1 ++ " )"
  return res

-- | Return the empty type
genEmpty :: Monad m => m (JointType, Joints CIs)
genEmpty = return (JT.bot, M.empty)

-------------------
-- HILL-CLIMBING --
-------------------

-- | Hill-climb from the current state. Return final state.
hillClimb :: (MonadIO m, PrimMonad m) => SearchT m (Double, JointType, CIs)
hillClimb = untilJustM step

-- | Given the run's current JointType and its shortened hash, take a
-- hillClimb step if there is a mutation with negative loss, else end
-- run, recording the minimum reached and return it as Just.
step :: (MonadIO m, PrimMonad m) => SearchT m (Maybe (Double, JointType, CIs))
step = do
  jt@(JT u0 u1) <- gets jointType
  (ddInfo, me@(ME mut _ _ _ _)) <- evoState `uses` ES.bestMut

  if ddInfo <= 0

    then do -- step case
    let h = shortHashStr jt
    liftIO $ putStr $ "" ++ gray ++ h ++ reset ++ " "
    liftIO $ putStr $ printf "%-22s" (pShowMut mut)
    liftIO $ putStr $ printf "%-10.3e" ddInfo
    mutJts <- flip TS.jointsOfMut mut =<< use (evoState.ES.typeState)
    printSomeJoints 60 mutJts

    zoom evoState (ES.pushMut me) -- APPLY MUT --

    jt' <- gets jointType -- new joint type
    visited %= HM.insert jt (Right jt')
    return Nothing -- signals to continue

    else do -- end case
    let h = shortHashStr jt
    liftIO $ putStr $ "Minimal type achieved [" ++ h ++ "]. Delta is "
    dInfo <- evoState `uses` ES.getIntroInfo
    liftIO $ putStrLn $ pShow dInfo ++ "."

    m <- gets numSymbols
    liftIO $ putStrLn $ "( 0x" ++ UT.toHex m u0
    liftIO $ putStrLn $ ", 0x" ++ UT.toHex m u1 ++ " )"
    typJtsL <- use (evoState.ES.typeState) >>= TS.toJoints
    let typJts = M.fromList $ fmap (,()) typJtsL
    printSomeJoints 999 typJts
    liftIO $ putStrLn ""

    visited %= HM.insert jt (Left dInfo)
    minima %= M.insert dInfo (jt, 1)
    res <- (dInfo, jt,) <$> use (evoState.ES.typeCIs)
    whenM ((best._1) `uses` (> dInfo)) $ best .= res
    return $ Just res -- signals end

-- | Hill-climb from the current state, but cancel run if visiting a
-- state that was already visited previously.
hillClimbMemo :: (MonadIO m, PrimMonad m) => SearchT m ()
hillClimbMemo = do
  jt <- gets jointType
  (visited `uses` HM.lookup jt >>=) $ \case
    Just next -> procStateCollision next -- interrupt/ends
    Nothing -> (step >>=) $ \case
      Nothing -> hillClimbMemo -- continue
      Just _  -> return () -- end

procStateCollision :: (MonadIO m, PrimMonad m) =>
                      Either Double JointType -> SearchT m ()
procStateCollision entry = do
  h <- gets (shortHashStr . jointType)
  liftIO $ putStr $ "" ++ yellow ++ h ++ reset ++ " "
  liftIO $ putStr $ "State already visited, ends at ["
  (endHash, dInfo) <- case entry of
    Left dInfo -> return (h, dInfo) -- already final
    Right jt' -> do -- inter-state --> find end state
      hm <- use visited
      let followStates a = case hm HM.! a of
            Left dInfo -> (shortHashStr a, dInfo)
            Right a'   -> followStates a'
      return $ followStates jt'

  liftIO $ putStr $ endHash ++ "]. Delta was "
  liftIO $ putStrLn $ pShow dInfo ++ "."
  liftIO $ putStrLn "" -- end space

  minima %= M.adjust (second (+1)) dInfo -- +1 visits
  return ()

--------------
-- PRINTING --
--------------

-- | Given a char width, print some joints in reverse order of counts
-- (most significant first). Use allCIs index from ES to get counts.
printSomeJoints :: (MonadIO m, PrimMonad m) => Int -> Joints b -> SearchT m ()
printSomeJoints qty jts = do
  allCIs <- gets allJointCIs
  liftIO $ putStrLn $ showSomeJoints qty $
    fmap snd $ L.sortOn (Down . fst) $ fmap swap $ M.toList $
    M.intersectionWith (const . CIs.jointCount) allCIs jts

-- NOTE: only for Syms < 256
showSomeJoints :: Int -> [(Sym, Sym)] -> String
showSomeJoints width ss
  | width < 5 = if null ss && width >= 2 then gray ++ "[]" ++ reset
                else gray ++ take width "[...]" ++ reset
  | otherwise = gray ++ '[':reset ++ go "" (width - 1) ss
  where
    go :: String -> Int -> [(Sym,Sym)] -> String
    go _ _ [] = "]"
    go sep w ((s0,s1):rest)
      | null rest && len + 1 <= w = sep' ++ str' ++ gray ++ "]" ++ reset
      | len + 5 <= w = sep' ++ str' ++ go "," (w - len) rest
      | otherwise = sep' ++ gray ++ "...]" ++ reset
      where
        str = showBytes [toEnum s0, toEnum s1]
        len = length sep + length str + 2
        str' = gray ++ '"':reset ++ str ++ gray ++ "\"" ++ reset
        sep' = gray ++ sep ++ reset
    -- pad s = s ++ replicate (width - length s) ' '

showBytes :: [Word8] -> String
showBytes = escapeChars . unpack . TE.decodeUtf8Lenient . BS.pack

escapeChars :: String -> String
escapeChars = concatMap $ \case
  '\n' -> "\\n"  -- newline with \n
  '\t' -> "\\t"  -- tab with \t
  '\r' -> "\\r"  -- carriage return with \r
  '\\' -> "\\\\" -- backslash with \\
  '\"' -> "\\\"" -- double quote with \"
  '\'' -> "\\'"  -- single quote with \'
  -- ','  -> "\\,"  -- for CSV
  c    -> [c]

hashStr :: Hashable a => a -> String
hashStr = printf ("%016x") . hash

shortHashStr :: Hashable a => a -> String
shortHashStr = take 7 . printf ("%016x") . hash
