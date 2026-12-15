{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables, RankNTypes #-}
{-# LANGUAGE TypeApplications, TypeOperators #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
module Diagram.Evolution.MutEntry (module Diagram.Evolution.MutEntry) where

import Control.Lens hiding (both,last1,Index,(:>),index)

import Data.Maybe
import qualified Data.IntMap.Strict as IM

import Diagram.Sym
import Diagram.Counts
import qualified Diagram.Simple as Simple
import Diagram.Pretty

import Diagram.JointType (JointType)
import Diagram.ConstrIntervals (CIs(..))
import qualified Diagram.ConstrIntervals as CIs

import qualified Diagram.Evolution.Mutation as Mut
import Diagram.Information (logFact)
import qualified Diagram.Evolution.Information as Info
import Diagram.Evolution.Mutation ( Mutation(..), MutType(..)
                                  , typeOfMut )
--------------------
-- MUTATION ENTRY --
--------------------
--  +--------------[ mut :: {Add|Del} ]--------------+
--  |                                                |
--  |      ddns :: ns' -> ns''   dnm :: nm -> nm'    |
--  |                                                |
--  |      / .[forall sym]. \                        |
--  |      | |  +--- n' ! | |       /  +--- nm ! \   |
--  |  log | | ddn  ----- | | + log | dnm  ----- |   |
--  |      | |  +--> n''! | |       \  +--> nm'! /   |
--  |      \ +------------+ /  |                  |  |
--  |         n_i for i < m    +-- new term n_m --+  |
--  |  where:                                        |
--  |    ddn = sign[Add/Del] * (CIs.symCounts + cor) |
--  |    dnm = (-1) * sum ddns `div` 2               |
--  |                                                |
--  +-----[ mutLoss = dnsLoss + dnmLoss ]------------+
data MutEntry = ME
  { _mutation        :: !Mutation -- mut
  , _ddSymCountsLoss :: !Double   -- pLoss
  , _ddSymCounts     :: !Counts   -- ddns
  , _dJointCount     :: !Int      -- dnm (ddnm)
  , _sites           :: !CIs }    -- cis
  deriving (Show,Eq)
makeLenses ''MutEntry

-- | Evaluate full loss given parameters
eval :: Int -> Int -> Int -> (Int,Int) -> MutEntry -> Double
eval m bigN nm (a,b) (ME mut dnsLoss _ dnm _)
  | isInfinite res = err' $ "Books.eval: infinite loss: "
                     ++ "m=" ++ show m
                     ++ ", bigN=" ++ show bigN
                     ++ ", nm=" ++ show nm
                     ++ ", (a,b)=" ++ show (a,b)
                     ++ ", mut=" ++ show mut
                     ++ ", dnsLoss=" ++ show dnsLoss
                     ++ ", dnm=" ++ show dnm
                     ++ ", dnmLoss=" ++ show dnmLoss
  | otherwise = res
  where
    res = dimLoss + dnmLoss + dnsLoss
    dimLoss = Info.dimMutLoss m bigN nm (a,b) mut
    vm = a*b -- ab
    dvm = Info.dabFromMut mut (a,b)
    vm' = vm + dvm
    dnmLoss = Info.dnmMutLoss m bigN nm vm' dnm
    err' = err . ("eval: " ++)

------------------
-- CONSTRUCTION --
------------------

-- TODO: turn all the (Sym -> Count) getters into batch getters since
-- the counts are now in IntMaps (not vec)

-- | Construct a mutation entry that needs no count correction.
fromParams :: (Sym -> Count) -> Mutation -> CIs -> MutEntry
fromParams n'Of mut cis = fromParamsWithDelta n'Of mut cis ddns
  where mutSymCounts = cis^.CIs.symCounts
        ddns = case typeOfMut mut of
          Add -> invert mutSymCounts
          Del -> mutSymCounts

-- | Construct a mutation entry with a count correction.
fromParamsWithCor :: (Sym -> Count) -> Mutation -> CIs -> Counts -> MutEntry
fromParamsWithCor n'Of mut cis@(CIs _ mutSymCounts _ _) cor =
  fromParamsWithDelta n'Of mut cis ddns
  where
    ddns = case typeOfMut mut of
      Add -> invert corMutSymCounts
      Del -> corMutSymCounts
    corMutSymCounts = mutSymCounts <> cor

-- | Construct a mutation entry given the delta delta sym count (ddns).
fromParamsWithDelta :: (Sym -> Count) -> Mutation -> CIs -> Counts -> MutEntry
fromParamsWithDelta n'Of mut cis ddns =
  ME mut loss ddns dnm cis
  where
    two_dnm = negate $ sum $ fromCounts ddns
    dnm = two_dnm `div` 2
    loss = sum $ flip IM.mapWithKey (fromCounts ddns) $
      \s ddn -> let n' = n'Of s
                    n'' = n' + ddn
                in logFact n' - logFact n''

-- | Inverse of a given mut entry after that mut has been applied.
recip :: MutEntry -> MutEntry
recip (ME mut loss ddns dnm cis) =
  ME (Mut.recip mut) (negate loss) (invert ddns) (negate dnm) cis

-----------
-- DEBUG --
-----------

validate :: JointType -> [Sym] -> (Sym -> Count) -> MutEntry -> MutEntry
validate jt str n'Of e@(ME mut loss ddns dnm (CIs mutJT mutCounts _ _))
  | odd two_dnm = err' $
    "Expected even number: " ++ show (two_dnm, ddns) ++ "\n"
    ++ "\nString (before):\n" ++ pShowStr jt    str ++ "\n\n"
    ++ "String (delta):\n"    ++ pShowStr mutJT str ++ "\n\n"
    ++ "String (after):\n"    ++ pShowStr jt'   str ++ "\n\n"
    ++ "  mut: " ++ show mut ++ "\n"
    ++ "  ddns (cis + cor): " ++ show ddns ++ "\n"
  | (2 * dnm) /= two_dnm = err' $
    "Delta joint count doesn't match with sum of delta symbol counts: "
    ++ show (dnm, two_dnm) ++ "\n"
    ++ "\nString (before):\n" ++ pShowStr jt    str ++ "\n\n"
    ++ "String (delta):\n"    ++ pShowStr mutJT str ++ "\n\n"
    ++ "String (after):\n"    ++ pShowStr jt'   str ++ "\n\n"
    ++ "  mut: " ++ show mut ++ "\n"
    ++ "  ddns (cis + cor): " ++ show ddns ++ "\n"
  | rel_err_loss > 0.01 && err_loss > 1 = err' $
    "Error on loss is not negligible (" ++ show rel_err_loss_pct ++ " %)\n"
    ++ "  Entry loss: "     ++ pShow loss         ++ "\n"
    ++ "  Actual loss: "    ++ pShow verif_loss   ++ "\n"
    ++ "  Absolute error: " ++ pShow err_loss     ++ "\n"
    ++ "  Relative error: " ++ pShow rel_err_loss ++ "\n"
    ++ "\n" ++ pShow e ++ "\n"
  | otherwise = e
  where
    two_dnm = negate $ sum $ fromCounts ddns
    verif_loss = sum losses
    err_loss = abs $ verif_loss - loss
    rel_err_loss = err_loss / loss
    rel_err_loss_pct = (/100) $ (fromIntegral :: Int -> Double) $
                       round $ rel_err_loss * 10000
    losses = flip IM.mapWithKey (fromCounts ddns) $ \s ddn -> do
      let n' = n'Of s
          n'' = n' + ddn
          verif_n   = fromMaybe 0 $ IM.lookup s ns
          verif_n'  = fromMaybe 0 $ IM.lookup s ns'
          verif_n'' = fromMaybe 0 $ IM.lookup s ns''
      case () of
        _ | n' /= verif_n' -> err' $
            "Count before mut (n') is not what it should be\n"
            ++ "\nString (before):\n" ++ pShowStrMark (==s) jt    str ++ "\n\n"
            ++ "String (delta):\n"    ++ pShowStrMark (==s) mutJT str ++ "\n\n"
            ++ "String (after):\n"    ++ pShowStrMark (==s) jt'   str ++ "\n\n"
            ++ "  mut: " ++ pShow mut ++ "\n"
            ++ "  sym: " ++ show s   ++ "\n"
            ++ "  n': "  ++ show n'  ++ "\n"
            ++ "  verif_n': " ++ show verif_n' ++ "\n\n"
            ++ "Full entry:\n" ++ pShow e ++ "\n"

          | n'' /= verif_n'' -> err' $
            "Count after mut (n'') is not what it should be\n"
            ++ "\nString (before):\n" ++ pShowStrMark (==s) jt    str ++ "\n\n"
            ++ "String (delta):\n"    ++ pShowStrMark (==s) mutJT str ++ "\n\n"
            ++ "String (after):\n"    ++ pShowStrMark (==s) jt'   str ++ "\n\n"
            ++ "  mut: " ++ pShow mut ++ "\n"
            ++ "  sym: " ++ show s   ++ "\n"
            ++ "  n': "  ++ show n'  ++ "\n"
            ++ "  n'': " ++ show n''
            ++ " (n': " ++ show n' ++ ", ddns: " ++ show ddn
            ++ " (cis: " ++ show (IM.lookup s (fromCounts mutCounts))
            ++ ", cor: " ++ show (ddn - fromMaybe 0 (fromCounts mutCounts IM.!? s)) ++ "))\n"
            ++ "  verif_n: "   ++ show verif_n   ++ "\n"
            ++ "  verif_n': "  ++ show verif_n'  ++ "\n"
            ++ "  verif_n'': " ++ show verif_n'' ++ "\n\n"
            ++ "Full entry:\n" ++ pShow e ++ "\n"

          | otherwise -> logFact n' - logFact n''

    ns    = Simple.symCounts str
    str'  = Simple.subst jt 256 str
    ns'   = Simple.symCounts str'
    jt'   = Mut.apply mut jt
    str'' = Simple.subst jt' 256 str
    ns''  = Simple.symCounts str''
    err' = err . ("validate: " ++)

err :: String -> a
err = error . ("MutEntry." ++)
