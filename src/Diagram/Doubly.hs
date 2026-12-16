module Diagram.Doubly (Doubly,D.Index,Sym) where

import qualified Data.Vector.Unboxed.Mutable as MU

import Diagram.Sym (Sym)
import qualified Diagram.Doubly.Internal as D

type Doubly s = D.Doubly MU.MVector s Sym
