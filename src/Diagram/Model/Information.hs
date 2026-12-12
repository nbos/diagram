{-# LANGUAGE LambdaCase, BangPatterns #-}
module Diagram.Model.Information (module Diagram.Model.Information) where

import Diagram.Information

import Diagram.Util

------------------
-- MODEL (m,ts) --
------------------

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

---------------------
-- STRING (N,ns,p) --
---------------------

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
