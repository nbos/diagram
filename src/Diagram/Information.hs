module Diagram.Information (module Diagram.Information) where

import Data.Bits (FiniteBits(countLeadingZeros, finiteBitSize))
import qualified Numeric.SpecFunctions as Spec
import qualified Codec.Elias.Natural as Elias
import qualified Codec.Arithmetic.Variety.BitVec as BV

-- | logBase 2 e :: log2e * nats = bits
log2e :: Double
log2e = 1.44269504088896340735992468100189214

-- | logBase2
log2 :: Double -> Double
log2 = (log2e*) . log

-- | log(x!)
logFact :: Int -> Double
logFact = iLogFactorial

-- | Natural logarithm of an integer
ilog :: Int -> Double
ilog = log . fromIntegral

iLog2Ceil :: Int -> Int
iLog2Ceil x | x <= 1 = case x of 1 -> 0
                                 0 -> e0
                                 _ -> e'
            | otherwise = iLog2FloorUnsafe (x - 1) + 1
  where e0 = error   "iLog2Ceil: input 0"
        e' = error $ "iLog2Ceil: negative input (" ++ show x ++ ")"

iLog2Floor :: Int -> Int
iLog2Floor x | x <= 0 = if x == 0 then e0 else e'
             | otherwise = iLog2FloorUnsafe x
  where e0 = error   "iLog2Floor: input 0"
        e' = error $ "iLog2Floor: negative input (" ++ show x ++ ")"

iLog2FloorUnsafe :: Int -> Int
iLog2FloorUnsafe x = finiteBitSize x - 1 - countLeadingZeros x

nats2bits :: Double -> Double
nats2bits = (*) log2e

eliasCodeLen :: Int -> Int
eliasCodeLen = BV.length
               . Elias.encodeDelta
               . fromIntegral

eliasInfo :: Int -> Double
eliasInfo = fromIntegral . eliasCodeLen

scaleInt :: Double -> Int -> Int
scaleInt scale = round . (scale*) . fromIntegral

logFactorial :: Double -> Double
logFactorial = Spec.logGamma . (+1)

iLogFactorial :: Int -> Double
iLogFactorial = Spec.logFactorial
