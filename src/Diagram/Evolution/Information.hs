module Diagram.Evolution.Information (module Diagram.Evolution.Information) where

import Data.Tuple.Extra (both)
import Diagram.Information (iLogFactorial)
import Diagram.Evolution.Mutation
import Diagram.Util

-- | log(x!)
logFact :: Int -> Double
logFact = iLogFactorial

-- | Natural logarithm of an integer
ilog :: Int -> Double
ilog = log . fromIntegral

----------------------
-- INTRO INFO DELTA --
----------------------

-- | Compute the info delta of the introduction of a joint type given
-- parameters, omitting effects on the encoding of parameters `m` and
-- `N`.
deltaInfo :: Int -> Int -> Int -> [(Int,Int)] -> (Int, Int) -> Double
deltaInfo = uncurry3 ((+) .: (+)) .::. deltaInfoComponents

-- | Return three components (terms) of the difference in information of
-- the modeled encoding of the string, omitting changes to parameters
-- `m` and `N`.
deltaInfoComponents :: Int -> Int -> Int -> [(Int,Int)] -> (Int, Int) ->
                       (Double, Double, Double)
deltaInfoComponents m bigN nm ils szs = ( tDeltaInfo m szs
                                        , nDeltaInfo m bigN nm szs
                                        , pDeltaInfo ils )

-- | Delta information on the encoding of the types after an
-- introduction of the m'th type with given dimensionality.
tDeltaInfo :: Int -> (Int, Int) -> Double
tDeltaInfo m (sz0, sz1) = 2*ilog m
  + 2*logFact m - logFact sz0 - logFact sz1
  - logFact (m - sz0) - logFact (m - sz1)

-- | Delta information on the encoding of the counts vector after an
-- introduction with given joint count and dimensionality
nDeltaInfo :: Int -> Int -> Int -> (Int, Int) -> Double
nDeltaInfo m bigN nm (sz0, sz1) = logFact num - logFact denom
                                  + logFact mm1 - logFact bigNpmm1
  where mm1 = m - 1
        bigNpmm1 = bigN + mm1
        vm = sz0 * sz1
        denom = mm1 + vm
        num = bigN - nm + denom

-- | Delta information on the encoding of the permutation after an
-- introduction having given effect on previously defined symbol's
-- counts (before, after)
pDeltaInfo :: [(Int,Int)] -> Double
pDeltaInfo = sum . fmap (uncurry (-) . both logFact)

--------------
-- MUT LOSS --
--------------

mutLoss :: Int -> Int -> Int -> [(Int,Int)] ->
           (Int, Int) -> Mutation -> Int -> Double
mutLoss m bigN nm ils (a,b) mut dnm =
  tMutLoss m (a,b) mut
  + nMutLoss m bigN nm (a,b) mut dnm
  + pMutLoss ils

-- BY COMPONENT --

-- | (1)
tMutLoss :: Int -> (Int, Int) -> Mutation -> Double
tMutLoss m (a,b) mut = case mut of
  AddLeft _  -> ilog (m-a) - ilog (a+1)
  AddRight _ -> ilog (m-b) - ilog (b+1)
  Add2 _ _   -> ilog ((m-a)*(m-b)) - ilog ((a+1)*(b+1))
  DelLeft _  -> ilog a - ilog (m-a+1)
  DelRight _ -> ilog b - ilog (m-b+1)
  Del2 _ _   -> ilog (a*b) - ilog ((m-a+1)*(m-b+1))

-- | tLoss for each type of Mutation
tMutLosses :: Int -> (Int, Int) -> [Double]
tMutLosses m (a,b) = [ addLeft
                  , addRight
                  , addLeft + addRight
                  , delLeft
                  , delRight
                  , delLeft + delRight ]
  where
    addLeft  = ilog (m-a) - ilog   (a+1)
    addRight = ilog (m-b) - ilog   (b+1)
    delLeft  = ilog    a  - ilog (m-a+1)
    delRight = ilog    b  - ilog (m-b+1)

-- | (2)
nMutLoss :: Int -> Int -> Int -> (Int, Int) -> Mutation -> Int -> Double
nMutLoss m bigN nm (a,b) mut dnm = logFact (bigN + mm1pab' - nm')
                                - logFact (bigN + mm1pab - nm)
                                + logFact mm1pab - logFact mm1pab'
  where
    nm' = nm + dnm
    mm1 = m - 1
    mm1pab = mm1 + ab
    mm1pab' = mm1 + ab'
    ab = a * b
    ab' = case mut of
      AddLeft _  -> ab + b
      AddRight _ -> ab + a
      Add2 _ _   -> ab + a + b + 1
      DelLeft _  -> ab - b
      DelRight _ -> ab - a
      Del2 _ _   -> ab - a - b + 1


-- | (3)
pMutLoss :: [(Int,Int)] -> Double
pMutLoss = sum . fmap (uncurry (-) . both logFact)

--------------------------
-- MUT LOSS BY VARIABLE --
--------------------------

-- TODO: factor w/ dimMutLosses
dimMutLoss :: Int -> Int -> Int -> (Int, Int) -> Mutation -> Double
dimMutLoss m bigN nm (a,b) mut = c + nlfmm1pab'
  where
    mm1 = m - 1
    mm1pab = mm1 + ab
    c :: Double
    c = - logFact (bigN + mm1pab - nm)
        + logFact mm1pab

    nlfmm1pab' :: Double
    nlfmm1pab' = - logFact (mm1pab + dab)
    ab = a * b
    dab = dabFromMut mut (a,b)

dabFromMut :: Mutation -> (Int, Int) -> Int
dabFromMut mut (a,b) = case mut of
  AddLeft _  -> b
  AddRight _ -> a
  Add2 _ _   -> a + b + 1
  DelLeft _  -> -b
  DelRight _ -> -a
  Del2 _ _   -> -a - b + 1

-- | Constant (per mut) for a given dim. Call once per step.
dimMutLosses :: Int -> Int -> Int -> (Int, Int) -> [Double]
dimMutLosses m bigN nm (a,b) = (c +) <$> nlfmm1pab's
  where
    mm1 = m - 1
    mm1pab = mm1 + ab
    c :: Double
    c = - logFact (bigN + mm1pab - nm)
        + logFact mm1pab

    nlfmm1pab's :: [Double]
    nlfmm1pab's = negate . logFact . (mm1pab +) <$> dabs (a,b)
    ab = a * b

dabs :: (Int, Int) -> [Int]
dabs (a, b) = [ b
              , a
              , a + b + 1
              , -b
              , -a
              , -a - b + 1 ]

vm's :: (Int, Int) -> [Int]
vm's (a,b) = ((a*b)+) <$> dabs (a,b)

-- | Changes at every nm change. Call once per mut entry per step, in
-- reverse order of dnm.
dnmMutLoss :: Int -> Int -> Int -> Int -> Int -> Double
dnmMutLoss m bigN nm vm' dnm = logFact (bigN + m - 1 - nm + vm' - dnm)
                               -- log ((N - nm' + m + vm' - 1)!)

-- | Constant for ddns. Call once per mut entry initialization. Maintain
-- value when ddns's change.
dnsMutLoss :: [(Int,Int)] -> Double
dnsMutLoss = sum . fmap (uncurry (-) . both logFact)
