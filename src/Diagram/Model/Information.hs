{-# LANGUAGE LambdaCase, BangPatterns #-}
module Diagram.Model.Information (module Diagram.Model.Information) where

import Control.Monad
import Control.Monad.Primitive (PrimMonad,PrimState)

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import qualified Data.IntMap.Strict as IM

import Streaming

import Diagram.Information
import qualified Diagram.Dynamic as Dyn

import Diagram.String
import Diagram.JointType (JointType)
import qualified Diagram.JointType as JT

import Diagram.Model (Model(Model, stringLen), numSymbols)

import Diagram.Util

codeLen :: PrimMonad m => Model (PrimState m) -> m Int
codeLen mdl = (ml + tl + bl + nl +) <$> liftA2 (+) sl rl
  where ml = mLen mdl
        tl = tsLen mdl
        bl = bigNLen mdl
        nl = nsLen mdl
        sl = ssLen mdl
        rl = rsLen mdl

infoLoss :: PrimMonad m => Model (PrimState m) -> Int -> JointType ->
            Map (Sym,Sym) Int -> m Double
infoLoss mdl k jt jts = (ml + tl + bl + rl +) <$> nsl
  where ml = fromIntegral $ mDelta mdl
        tl = fromIntegral $ tsDelta mdl
        bl = fromIntegral $ bigNDelta mdl k
        nsl = nssInfoDelta mdl k jts -- n * s splifies
        rl = rsInfoDelta k jt

mtnDelta :: Model m -> Int -> Int
mtnDelta mdl k = ml + tl + bl
  where ml = mDelta mdl
        tl = tsDelta mdl
        bl = bigNDelta mdl k

nsrInfoLoss :: PrimMonad m => Model (PrimState m) -> Int -> JointType ->
               Map (Sym,Sym) Int -> m Double
nsrInfoLoss mdl k jt jts = (rl +) <$> nsl
  where nsl = nssInfoDelta mdl k jts -- n * s simplifies
        rl = rsInfoDelta k jt

-- m :: numSymbols

mInfo :: Model m -> Double
mInfo = fromIntegral . mLen
mLen :: Model m -> Int
mLen = mLen_ . numSymbols
mLen_ :: Int -> Int
mLen_ = eliasCodeLen . (+(-256))

mDelta :: Model m -> Int
mDelta = mDelta_ . numSymbols
mDelta_ :: Int -> Int
mDelta_ m = mLen_ (m+1) - mLen_ m

-- ts :: Types

tsInfo :: Model m -> Double
tsInfo = fromIntegral . tsLen
tsLen :: Model m -> Int
tsLen = tsLen_ . numSymbols
tsLen_ :: Int -> Int
tsLen_ m = m*m - m - 65280

tsDelta :: Model m -> Int
tsDelta = tsDelta_ . numSymbols
tsDelta_ :: Int -> Int
tsDelta_ m = tsLen_ (m+1) - tsLen_ m

-- N :: Total count

bigNInfo :: Model m -> Double
bigNInfo = fromIntegral . bigNLen
bigNLen :: Model m -> Int
bigNLen = bigNLen_ . stringLen
bigNLen_ :: Int -> Int
bigNLen_ = eliasCodeLen

-- | Given model and introduced count `k`
bigNDelta :: Model m -> Int -> Int
bigNDelta = bigNDelta_ . stringLen
bigNDelta_ :: Int -> Int -> Int
bigNDelta_ bigN k = bigNLen_ (bigN - k) - bigNLen_ bigN

-- ns :: Counts

nsInfo :: Model m -> Double
nsInfo mdl = nsInfo_ (numSymbols mdl) (stringLen mdl)
nsLen :: Model m -> Int
nsLen = ceiling . nsInfo
nsInfo_ :: Int -> Int -> Double
nsInfo_ m bigN = log2e * ( iLogFactorial (bigN + m - 1)
                           - iLogFactorial (m - 1)
                           - iLogFactorial bigN )

-- | Given model and introduced count `k`
nsDelta :: Model m -> Int -> Int
nsDelta = ceiling .: nsInfoDelta

-- | Given model and introduced count `k`
nsInfoDelta :: Model m -> Int -> Double
nsInfoDelta mdl = nsInfoDelta_ (numSymbols mdl) (stringLen mdl)
nsInfoDelta_ :: Int -> Int -> Int -> Double
nsInfoDelta_ m bigN k = log2e * ( iLogFactorial (bigN + m - k)
                                  + iLogFactorial bigN
                                  - iLogFactorial (bigN + m - 1)
                                  - log (fromIntegral m)
                                  - iLogFactorial (bigN - k) )

-- ss :: String

ssInfo :: PrimMonad m => Model (PrimState m) -> m Double
ssInfo (Model _ bigN ns _)
  | bigN <= 1 = return 0
  | otherwise = do
      ldenom <- Dyn.foldl' (flip ((+) . iLogFactorial)) 0.0 ns
      return $ log2e * (iLogFactorial bigN - ldenom)

ssLen :: PrimMonad m => Model (PrimState m) -> m Int
ssLen = fmap ceiling . ssInfo

-- | Given the model, count of the introduced JointType and counts of
-- covered Joints
ssInfoDelta :: PrimMonad m => Model (PrimState m) -> Int -> Map (Sym,Sym) Int -> m Double
ssInfoDelta mdl k jtnm = flip (ssInfoDelta_ bigN) k
                         <$> deltaCounts mdl jtnm
  where bigN = stringLen mdl

-- | Given a list of n-counts before and after the introduction of a
-- type
ssInfoDelta_ :: Int -> [(Int,Int)] -> Int -> Double
ssInfoDelta_ bigN dns k
  | k /= sum (uncurry (-) <$> dns) = -- invariant
      error $ "Model.ssInfoDelta_: invalid params " ++ show (k,dns)
  | otherwise = log2e * ( iLogFactorial (bigN - k)
                          + sum (iLogFactorial <$> ns)
                          - iLogFactorial bigN
                          - iLogFactorial k -- n
                          - sum (iLogFactorial <$> ns'))
  where (ns,ns') = unzip dns

-- | Given the model and counts of joints covered by a JointType, return
-- the before/after values of the affected n-counts (unlabeled)
deltaCounts :: PrimMonad m => Model (PrimState m) -> Map (Sym,Sym) Int -> m [(Int,Int)]
deltaCounts (Model _ _ ns _) jtnm =
  forM (IM.toAscList im) $ \(s,d) ->
    Dyn.read ns s >>= \n -> return (n, n-d)
  where
    jtns = M.toAscList jtnm
    im0 = IM.fromAscListWith (+) $ first fst <$> jtns
    im1 = IM.fromListWith (+) $ first snd <$> jtns
    im = IM.unionWith (+) im0 im1

-- ns * ss, Simplifications

nssInfoDelta :: PrimMonad m => Model (PrimState m) -> Int -> Map (Sym,Sym) Int -> m Double
nssInfoDelta mdl k jtnm = flip (nssInfoDelta_ m bigN) k
                          <$> deltaCounts mdl jtnm
  where m = numSymbols mdl
        bigN = stringLen mdl

nssInfoDelta_ :: Int -> Int -> [(Int,Int)] -> Int -> Double
nssInfoDelta_ m bigN dns k = log2e * ( iLogFactorial (bigN + m - k)
                                       - iLogFactorial (bigN + m - 1)
                                       - log (fromIntegral m)
                                       + sum (iLogFactorial <$> ns)
                                       - sum (iLogFactorial <$> ns')
                                       - iLogFactorial k )
  where (ns,ns') = unzip dns

-- rs :: Resolutions

rsInfo :: PrimMonad m => Model (PrimState m) -> m Double
rsInfo = fmap fromIntegral . rsLen
rsLen :: PrimMonad m => Model (PrimState m) -> m Int
rsLen (Model ts _ _ mks) = do
  vs <- fromIntegral . JT.variety <<$>> Dyn.toList ts
  ks <- fromIntegral <<$>> Dyn.toList mks
  return $ sum $ flip2 zipWith ks vs $ \k v ->
    k * ceiling (log2 v) -- ceiling at each b.c. they can't be encoded
                         -- together (earlier k's depend on later k's)

rsInfoDelta :: Int -> JointType -> Double
rsInfoDelta k = rsInfoDelta_ k . JT.variety
rsInfoDelta_ :: Int -> Int -> Double
rsInfoDelta_ k v = fromIntegral k * log2 (fromIntegral v)
