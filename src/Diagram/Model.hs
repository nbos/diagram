{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE LambdaCase, BangPatterns #-}
module Diagram.Model (module Diagram.Model) where

import Control.Lens
import Control.Monad.Primitive (PrimMonad,PrimState)

import qualified Diagram.Counts as Ns
import Diagram.Information
import qualified Diagram.Dynamic as Dyn
import Diagram.JointType (JointType)
import qualified Diagram.JointType as JT
import Diagram.StringState (StringState)
import qualified Diagram.StringState as SS

import Diagram.Util

data Model s = Model
  { _types :: !(Dyn.Boxed s JointType) -- :: [m - 256]JointType
  , _string :: !(StringState s) } -- ns :: [m]Int
makeLenses ''Model

-------------
-- METHODS --
-------------

codeLen :: PrimMonad m => Model (PrimState m) -> m Int
codeLen mdl = sum <$> codeLenComponents mdl

codeLenComponents :: PrimMonad m => Model (PrimState m) -> m [Int]
codeLenComponents (Model ts ss) = do
  dims <- JT.dims <<$>> Dyn.toList ts
  return [ mLen m
         , tsLen m dims
         , bigNLen bigN
         , nsLen m bigN
         , pLen bigN nsL ]
  where
    m = ss^.SS.numSymbols
    bigN = ss^.SS.stringLen
    nsL = Ns.elems $ ss^.SS.symCounts

--------------
-- CODE LEN --
--------------

-- m :: Symbol (type) count

mLen :: Int -> Int
mLen m = eliasCodeLen (m - 256)

-- ts :: Types

tLen :: Int -> (Int, Int) -> Int
tLen m (a,b) = dimLen + choiceLen
  where
    dimLen = iLog2Ceil (a*b) -- as one number
    choiceLen = ceiling $ lnum - ldenom -- as another number
    lnum = 2 * logFact m
    ldenom = logFact a + logFact (m-a)
             + logFact b + logFact (m-b)

tsLen :: Int -> [(Int,Int)] -> Int
tsLen _ [] = 0
tsLen m0 dims = sum $ zipWith tLen ms dims
  where ms = scanl (\m (a,b) -> (a*b) + m) m0 (init dims)

-- N :: Symbol (token) count

bigNLen :: Int -> Int
bigNLen = eliasCodeLen

-- ns :: Counts

nsLen :: Int -> Int -> Int
nsLen = ceiling .: nsInfo

nsInfo :: Int -> Int -> Double
nsInfo m bigN = log2e * ( logFact (bigN + m - 1)
                          - logFact (m - 1)
                          - logFact bigN )

-- p :: String Permutation

pLen :: Int -> [Int] -> Int
pLen = ceiling .: pInfo

pInfo :: Int -> [Int] -> Double
pInfo bigN ns
  | bigN <= 1 = 0
  | otherwise = log2e * ( logFact bigN
                          - sum (logFact <$> ns) )
