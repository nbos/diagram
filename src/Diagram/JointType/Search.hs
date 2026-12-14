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
import Diagram.Pretty

import qualified Diagram.UnionType as UT
import Diagram.JointType (JointType(JT))
import qualified Diagram.JointType.Random as JT

import Diagram.Joints (Joints, Joints2S)
import qualified Diagram.Joints as Jts
import Diagram.ConstrIntervals.Internal (CIs)
import qualified Diagram.ConstrIntervals.Internal as CIs

import Diagram.JointType.Evolution.MutEntry (MutEntry(ME))
import qualified Diagram.JointType.Evolution.TypeState as TS
import Diagram.JointType.Evolution (EvolutionState)
import qualified Diagram.JointType.Evolution as ES

import Diagram.Util

type SearchT m = StateT (SearchState (PrimState m)) m
data SearchState s = SearchState
  { _initsCount  :: !Int
  , _minima      :: !(Map Double (JointType, Count))
  , _visited     :: !(HashMap JointType (Either Double JointType))
  , _evoState    :: !(EvolutionState s)
  , _jointsIndex :: !(Joints2S CIs) } -- two-way sized index for rand gen
makeLenses ''SearchState

-- GETTERS --

numSymbols :: SearchState s -> Int
numSymbols = evoState `views` ES.numSymbols

allJointCIs :: SearchState s -> (Joints CIs)
allJointCIs = view (evoState.ES.jointCIs)

getBest :: SearchState s -> (Double, JointType)
getBest = minima `views` (fmap fst . M.findMin)

-----------
-- ENTRY --
-----------

-- | Given parameters, run hill-climbing NUM times, return the best type
hillClimbN :: forall m. (PrimMonad m, MonadIO m) => Int -> Int -> Int ->
              Doubly (PrimState m) -> U.Vector Int -> Joints CIs ->
              RandT StdGen m (Double, JointType)
hillClimbN num m bigN dly ns allCIs = do
  let jtx = Jts.sized $ Jts.doubleIndex m allCIs
  (jt, jtCIs) <- genRandom m jtx
  est <- ES.init_ m bigN dly ns allCIs (jt,jtCIs)
  let sst = SearchState 1 M.empty HM.empty est jtx
  evalStateT go sst
  where
    go :: SearchT (RandT StdGen m) (Double, JointType)
    go = do
      hillClimbMemo
      i <- use initsCount
      if i < num then do initsCount += 1 -- step
                         jtx <- use jointsIndex
                         (jt, jtCIs) <- lift $ genRandom m jtx
                         evoState %== ES.reinit (jt, jtCIs)
                         go
        else
        minima `uses` (fmap fst . M.findMin) -- end

-- | Generate a random JointType and announce to stdout
genRandom :: (PrimMonad m, MonadIO m) => Int -> Joints2S a ->
             RandT StdGen m (JointType, Joints a)
genRandom m jtx = do
  res@(jt@(JT u0 u1), _) <- JT.genRandom jtx
  liftIO $ putStrLn $ "Generated random type [" ++ shortHashStr jt ++ "]:"
  liftIO $ putStrLn $ "( 0x" ++ UT.toHex m u0
  liftIO $ putStrLn $ ", 0x" ++ UT.toHex m u1 ++ " )"
  return res

-------------------
-- HILL-CLIMBING --
-------------------

-- | Return current joint type with a short hash identifier
namedState :: (MonadIO m, PrimMonad m) =>
              SearchT (RandT StdGen m) (String, JointType)
namedState = toFst shortHashStr <$> evoState `uses` ES.jointType

-- | Hill-climb from the current state. Return final state.
hillClimb :: (MonadIO m, PrimMonad m) =>
             SearchT (RandT StdGen m) (Double, JointType, CIs)
hillClimb = untilJustM (namedState >>= uc step)

-- | Given the run's current JointType and its shortened hash, take a
-- hillClimb step if there is a mutation with negative loss, else end
-- run, recording the minimum reached and return it as Just.
step :: (MonadIO m, PrimMonad m) => String -> JointType ->
        SearchT (RandT StdGen m) (Maybe (Double, JointType, CIs))
step h jt@(JT u0 u1) = do
  (ddInfo, me@(ME mut _ _ _ _)) <- evoState `uses` ES.bestMut

  if ddInfo <= 0
    then do -- step case
      liftIO $ putStr $ "" ++ gray ++ h ++ reset ++ " "
      liftIO $ putStr $ printf "%-22s" (pShowMut mut)
      liftIO $ putStr $ printf "%-10.3e" ddInfo
      mutJts <- flip TS.jointsOfMut mut =<< use (evoState.ES.typeState)
      printSomeJoints 60 mutJts

      zoom evoState (ES.pushMut me) -- PUSH MUT --
      jt' <- evoState `uses` ES.jointType
      visited %= HM.insert jt (Right jt')
      return Nothing

    else do -- end case
      liftIO $ putStr $ "Minimal type achieved [" ++ h ++ "]. Delta is "
      dInfo <- evoState `uses` ES.getIntroInfo
      liftIO $ putStrLn $ pShow dInfo ++ "."

      m <- gets numSymbols
      liftIO $ putStrLn $ "( 0x" ++ UT.toHex m u0
      liftIO $ putStrLn $ ", 0x" ++ UT.toHex m u1 ++ " )"
      typJtsL <- use (evoState.ES.typeState) >>= TS.toJoints
      let typJts = M.fromList $ fmap (,()) typJtsL
      printSomeJoints 999 typJts
      liftIO $ putStrLn "" -- end space

      visited %= HM.insert jt (Left dInfo)
      minima %= M.insert dInfo (jt, 1)
      Just . (dInfo, jt,) -- end
        <$> use (evoState.ES.typeCIs)

-- | Hill-climb from the current state, but cancel run if visiting a
-- state that was already visited previously.
hillClimbMemo :: (MonadIO m, PrimMonad m) => SearchT (RandT StdGen m) ()
hillClimbMemo = do
  (h, jt) <- namedState
  (visited `uses` HM.lookup jt >>=) $ \case
    Just next -> procStateCollision h next -- interrupt/ends
    Nothing -> (step h jt >>=) $ \case
      Nothing -> hillClimbMemo -- continue
      Just _  -> return () -- end

procStateCollision :: (MonadIO m, PrimMonad m) => String ->
                      Either Double JointType -> SearchT (RandT StdGen m) ()
procStateCollision h entry = do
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
printSomeJoints :: (MonadIO m, PrimMonad m) =>
                   Int -> Joints b -> SearchT (RandT StdGen m) ()
printSomeJoints qty jts = do
  allCIs <- gets allJointCIs
  liftIO $ putStrLn $ showSomeJoints qty $
    fmap snd $ L.sortOn (Down . fst) $ fmap swap $ M.toList $
    M.intersectionWith (const . CIs.jointCount) allCIs jts

-- NOTE: only for Syms < 256
showSomeJoints :: Int -> [(Sym, Sym)] -> String
showSomeJoints width ss
  | width < 5 = pad (if null ss && width >= 2 then gray ++ "[]" ++ reset
                     else gray ++ take width "[...]" ++ reset)
  | otherwise = pad (gray ++ '[':reset ++ go "" (width - 1) ss)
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

    pad s = s ++ replicate (width - length s) ' '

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
