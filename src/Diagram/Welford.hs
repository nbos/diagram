{-# LANGUAGE TemplateHaskell #-}
module Diagram.Welford (module Diagram.Welford) where

import Control.Lens
import qualified Numeric.SpecFunctions as Spec

data Welford = W
  { _count :: !Int
  , _mean  :: !Double
  , _bigM2 :: !Double }
  deriving (Show, Eq, Ord)
makeLenses ''Welford

singleton :: Double -> Welford
singleton x = W 1 x 0.0

push :: Double -> Welford -> Welford
push x (W n mu m2) = W n' mu' m2'
  where n' = n + 1
        d = x - mu
        mu' = mu + d/fromIntegral n'
        m2' = m2 + d*(x - mu')

-- | Using sample ("unbiased") variance for this---and the whole module
variance :: Welford -> Double
variance (W n _ m2) = m2 / fromIntegral (n - 1)

cdf :: Double -> Welford -> Double
cdf x (W n mu m2) = 0.5 * (1 + Spec.erf ((x - mu) / sqrt (2*var)))
  where var = m2 / fromIntegral (n - 1)

quantile :: Double -> Welford -> Double
quantile p (W n mu m2) = mu + sqrt (2*var) * Spec.invErf (2*p - 1)
  where var = m2 / fromIntegral (n - 1)
