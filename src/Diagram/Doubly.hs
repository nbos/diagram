module Diagram.Doubly
  ( Doubly, Sym
  , D.Index
  , D.traceShow
  , D.nullIdx
  , D.new
  , D.capacity
  , D.null
  , D.full
  , D.headKey
  , D.lastKey
  , D.lastElem
  , D.member
  , (D.!)
  , (D.!?)
  , D.read
  , D.readMaybe
  , D.write
  , D.growBy
  , D.grow
  , D.fromList
  , D.fromStream
  , D.toList
  , D.prev
  , D.prevKey
  , D.unsafePrevKey
  , D.next
  , D.nextKey
  , D.unsafeNextKey
  , D.modify
  , D.delete
  , D.streamKeysOf
  , D.streamKeysOfJoint
  , D.subst2
  , D.cons
  , D.tryCons
  , D.snoc
  , D.trySnoc
  , D.tryUncons
  , D.tryUnsnoc
  , D.shiftL
  , D.shiftR
  , D.stream
  , D.streamWithKey
  , D.streamWithKeyFrom
  , D.streamKeys
  , D.streamFrom
  , D.streamKeysFrom
  , D.toRevList
  , D.revStream
  , D.revStreamFrom
  , D.revStreamKeys
  , D.revStreamKeysFrom ) where

import qualified Data.Vector.Unboxed.Mutable as MU
import qualified Diagram.Doubly.Internal as D
import Diagram.Sym
type Doubly s = D.Doubly MU.MVector s Sym
