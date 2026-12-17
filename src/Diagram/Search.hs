{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables, RankNTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

module Diagram.Search (module Diagram.Search) where

import Prelude hiding (init)
import System.Random (StdGen)
import System.IO (Handle, hPutStrLn)

import Control.Monad.Extra
import Control.Monad.State.Strict
import Control.Lens hiding (both,last1,Index,(:>),index)

import Text.Printf (printf)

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

import Diagram.Sym (Sym)
import Diagram.Counts
import Diagram.Primitive (PrimMonad(..),RealWorld)
import Diagram.Information (ilog)
import Diagram.Pretty

import Diagram.Welford (Welford)
import qualified Diagram.Welford as G
import qualified Diagram.UnionType as UT
import Diagram.JointType (JointType(JT))
import qualified Diagram.JointType as JT
import qualified Diagram.JointType.Random as JT
import Diagram.Joints (Joints, Joints2S)
import qualified Diagram.Joints as Jts
import Diagram.ConstrIntervals.Internal (CIs)
import qualified Diagram.ConstrIntervals.Internal as CIs

import Diagram.StringState (StringState)
import qualified Diagram.StringState as SS
import Diagram.Evolution (EvolutionState)
import qualified Diagram.Evolution as ES
import Diagram.Evolution.MutEntry (MutEntry(ME))
import qualified Diagram.Evolution.TypeState as TS

import Diagram.Util

type SearchT m = StateT (SearchState (PrimState m)) m
data SearchState s = SS
  { _logHandle   :: !(Handle, Int)
  , _stdGen      :: !(StdGen)
  , _best        :: !(Double, JointType, CIs)
  , _distr       :: !(Welford)
  , _minima      :: !(Map Double (JointType, Count))
  , _visited     :: !(HashMap JointType (Either Double JointType))
  , _jointsIndex :: !(Joints2S CIs) -- two-way sized index for rand gen
  , _evoState    :: !(EvolutionState s)
  }
makeLenses ''SearchState

-- GETTERS --

numSymbols :: SearchState s -> Int
numSymbols = evoState `views` ES.numSymbols

allJointCIs :: SearchState s -> (Joints CIs)
allJointCIs = view (evoState.ES.string.SS.jointCIs)

getBest :: SearchState s -> (Double, JointType)
getBest = minima `views` (fmap fst . M.findMin)

jointType :: SearchState s -> JointType
jointType = evoState `views` ES.jointType

-- | Modeling the distribution of minima scores as a Gaussian, we
-- truncate the PDF at the minimum (best) dInfo, take the mean of this
-- left tail with a P=1/n, we produce an estimation of the value of
-- going for another run. We can use the expectedImprovement after a
-- certain number of initial runs to mark a standard effort to follow
-- for all other introductions of the run.
expectedImprovement :: SearchState s -> Double
expectedImprovement (SS _ _ (b,_,_) g _ _ _ _) = betterProb * betterExpVal
  where betterExpVal = G.rightTruncatedMean b g
        betterProb = recip $ fromIntegral (g^.G.weight)

-----------
-- ENTRY --
-----------

-- | Monomorphic entry point
runSearch :: Handle -> StdGen -> StringState RealWorld -> IO ()
runSearch h g ss = init h g ss >>= \st -> void $ runStateT (forever rerun) st

-- | Construct a new search state and run hill climbing starting from a
-- randomly sampled joint type.
init :: (PrimMonad m, MonadIO m) => Handle -> StdGen ->
        StringState (PrimState m) -> m (SearchState (PrimState m))
init h gen ss = SS (h,4) gen' best0 G.empty M.empty HM.empty jtx
                <$> ES.init_ ss jt1
                >>= execStateT hillClimb
  where
    m = ss^.SS.numSymbols
    allCIs = ss^.SS.jointCIs
    jtx = Jts.sized (Jts.doubleIndex m allCIs)
    (jt1, gen') = JT.genRandom jtx gen
    loss0 = 2*ilog m -- (positive)
    best0 = (loss0, JT.bot, CIs.empty)
{-# SPECIALIZE init :: Handle -> StdGen -> StringState RealWorld ->
                       IO (SearchState RealWorld) #-}

rerun :: (PrimMonad m, MonadIO m) => SearchT m ()
rerun = ((evoState %==) . ES.reinit =<< genRandom)
        >> hillClimbMemo
{-# SPECIALIZE rerun :: SearchT IO () #-}

-- | Generate a random JointType and announce to stdout
genRandom :: MonadIO m => SearchT m (JointType, Joints CIs)
genRandom = do
  m <- gets numSymbols
  jtx <- use jointsIndex
  res@(jt@(JT u0 u1), _) <- stdGen %%= JT.genRandom jtx
  liftIO $ putStrLn $ "Generated random type [" ++ shortHashStr jt ++ "]:"
  liftIO $ putStrLn $ "( 0x" ++ UT.toHex m u0
  liftIO $ putStrLn $ ", 0x" ++ UT.toHex m u1 ++ " )"
  return res
{-# SPECIALIZE genRandom :: SearchT IO (JointType, Joints CIs) #-}

-------------------
-- HILL-CLIMBING --
-------------------

-- | Hill-climb from the current state. Return final state.
hillClimb :: (MonadIO m, PrimMonad m) => SearchT m (Double, JointType, CIs)
hillClimb = untilJustM step
{-# SPECIALIZE hillClimb :: SearchT IO (Double, JointType, CIs) #-}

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
    liftIO $ printf "%-22s" (pShowMut mut)
    liftIO $ printf "%-10.3e" ddInfo
    mutJts <- flip TS.jointsOfMut mut =<< use (evoState.ES.typeState)
    printSomeJoints 60 mutJts

    zoom evoState (ES.pushMut me) -- APPLY MUT --

    !jt' <- gets jointType -- new joint type
    visited %= HM.insert jt (Right jt')
    return Nothing -- signals to continue

    else do -- end case
    let hsh = shortHashStr jt
    liftIO $ putStr $ "Minimal type achieved [" ++ hsh ++ "]. Delta is "
    !dInfo <- evoState `uses` ES.getIntroInfo
    liftIO $ putStrLn $ pShow dInfo ++ "."

    m <- gets numSymbols
    liftIO $ putStrLn $ "( 0x" ++ UT.toHex m u0
    liftIO $ putStrLn $ ", 0x" ++ UT.toHex m u1 ++ " )"
    typJtsL <- use (evoState.ES.typeState) >>= TS.toJoints
    let typJts = M.fromList $ fmap (,()) typJtsL
    printSomeJoints 999 typJts
    liftIO $ putStrLn ""

    !cis <- use $ evoState.ES.typeCIs
    let res = (dInfo, jt,cis)
    whenM ((best._1) `uses` (> dInfo)) $ best .= res
    distr %= G.push dInfo
    minima %= M.insert dInfo (jt, 1)
    visited %= HM.insert jt (Left dInfo)
    writeLineCSV dInfo hsh jt

    return $ Just res -- signals end
{-# SPECIALIZE step :: SearchT IO (Maybe (Double, JointType, CIs)) #-}

-- | Hill-climb from the current state, but cancel run if visiting a
-- state that was already visited previously.
hillClimbMemo :: (MonadIO m, PrimMonad m) => SearchT m ()
hillClimbMemo = do
  jt <- gets jointType
  (visited `uses` HM.lookup jt >>=) $ \case
    Just next -> procStateCollision jt next -- interrupt/ends
    Nothing -> (step >>=) $ \case
      Nothing -> hillClimbMemo -- continue
      Just _  -> return () -- end
{-# SPECIALIZE hillClimbMemo :: SearchT IO () #-}

procStateCollision :: (MonadIO m, PrimMonad m) => JointType ->
                      Either Double JointType -> SearchT m ()
procStateCollision jt entry = do
  hsh <- gets (shortHashStr . jointType)
  liftIO $ putStr $ "" ++ yellow ++ hsh ++ reset ++ " "
  liftIO $ putStr $ "State already visited, ends at ["
  (dInfo, hsh', jt') <- case entry of
    Left dInfo -> return (dInfo, hsh, jt) -- already final
    Right jt' -> do -- inter-state --> find end state
      hm <- use visited
      let followStates a = case hm HM.! a of
            Left dInfo -> (dInfo, shortHashStr a, a)
            Right a'   -> followStates a'
      return $ followStates jt'

  liftIO $ putStr $ hsh' ++ "]. Delta was "
  liftIO $ putStrLn $ pShow dInfo ++ "."
  liftIO $ putStrLn "" -- end space

  distr %= G.push dInfo
  minima %= M.adjust (second (+1)) dInfo -- +1 visits
  writeLineCSV dInfo hsh' jt'
  return ()
{-# SPECIALIZE procStateCollision :: JointType -> Either Double JointType ->
                                     SearchT IO () #-}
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

writeLineCSV :: MonadIO m => Double -> String -> JointType -> SearchT m ()
writeLineCSV dInfo hsh (JT u0 u1) = do
  (h, c1width) <- use logHandle
  m <- gets numSymbols
  c1e <- do
    let c1e_ = printf "%.1f" dInfo
        c1eLen = length c1e_
    when (c1eLen > c1width) $ logHandle._2 .= c1eLen
    return $ (if c1eLen < c1width then replicate (c1width - c1eLen) ' ' ++ c1e_
               else c1e_)

  liftIO $ hPutStrLn h $ c1e ++ ", " ++ hsh
    ++ ", 0x" ++ UT.toHex m u0
    ++ ", 0x" ++ UT.toHex m u1
