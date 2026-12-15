{-# LANGUAGE TemplateHaskell #-}

module Diagram.Welford (module Diagram.Welford) where

import Control.Lens
import qualified Numeric.SpecFunctions as Spec

data Welford = W
  { _weight :: !Int
  , _mean   :: !Double
  , _bigM2  :: !Double }
  deriving (Show, Eq, Ord)
makeLenses ''Welford

-- CONSTRUCTION --

empty :: Welford
empty = W 0 0 0.0

singleton :: Double -> Welford
singleton x = W 1 x 0.0

push :: Double -> Welford -> Welford
push x (W n mu m2) = W n' mu' m2'
  where n' = n + 1
        d = x - mu
        mu' = mu + d/fromIntegral n'
        m2' = m2 + d*(x - mu')

-- PARAMS --

-- | Using sample ("unbiased") variance for this---and the whole module
variance :: Welford -> Double
variance (W n _ m2) | n <= 1 = 0
                    | otherwise = m2 / fromIntegral (n - 1)

-- | Sample standard deviation
stddev :: Welford -> Double
stddev = sqrt . variance

-- FUNCTIONS --

pdf :: Double -> Welford -> Double
pdf x w | sd == 0 = if x == mu then infinity else 0
        | otherwise = phi ((x - mu) / sd) / sd
  where mu = w^.mean
        sd = stddev w
        infinity = 1/0

cdf :: Double -> Welford -> Double
cdf x w | sd == 0 = if x < mu then 0 else 1
        | otherwise = bigPhi ((x - mu) / sd)
  where mu = w^.mean
        sd = stddev w

quantile :: Double -> Welford -> Double
quantile p w | sd == 0 = mu
             | otherwise = mu + sd * invBigPhi p
  where mu = w^.mean
        sd = stddev w

-- | Mean of the given Gaussian truncated on the right by a given
-- value. Equals the expected value conditioned on it being LT the given
-- value.
rightTruncatedMean :: Double -> Welford -> Double
rightTruncatedMean b w | sd == 0 = mu
                       | otherwise = mu - sd * invMills beta
  where mu = w^.mean
        sd = stddev w
        beta = (b - mu) / sd

-------------------------------
-- STANDARD NORMAL FUNCTIONS --
-------------------------------

-- | Standard normal PDF
phi :: Double -> Double
phi z = exp (-0.5 * z * z) / sqrt (2 * pi)

-- | Standard normal CDF
bigPhi :: Double -> Double
bigPhi z = 0.5 * Spec.erfc (-z / sqrt 2)

-- | Inverse of the standard normal CDF (probit)
invBigPhi :: Double -> Double
invBigPhi p = -sqrt 2 * Spec.invErfc (2 * p)

-- | Equals `phi(z) / bigPhi(z)`, inverse Mills ratio
invMills :: Double -> Double
invMills z | z < -30 = t + 1/t - 2/t^(3 :: Int) + 10/t^(5 :: Int)
           | otherwise = phi z / bigPhi z
  where t = negate z
