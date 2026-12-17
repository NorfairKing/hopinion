{-# LANGUAGE NoMonomorphismRestriction #-}

-- A use of a lazy left fold from each of the modules that define one.
module LeftFolds where

import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.ByteString.Short as BSh
import qualified Data.IntMap as IM
import qualified Data.IntMap.Strict as IMS
import qualified Data.IntSet as IS
import qualified Data.List as L
import qualified Data.Set as Set
import qualified Data.Text.Lazy as TL
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Primitive as VP
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Strict as VSt
import qualified Data.Vector.Unboxed as VU
import qualified GHC.List as GL
import qualified Data.HashMap.Lazy as HML

a1 = BC.foldl
a2 = BL.foldl
a3 = BLC.foldl
a4 = BSh.foldl
a5 = IM.foldl
a6 = IMS.foldl
a7 = IS.foldl
a8 = L.foldl
a9 = Set.foldl
a10 = TL.foldl
a11 = VG.foldl
a12 = VP.foldl
a13 = VS.foldl
a14 = VSt.foldl
a15 = VU.foldl
a16 = GL.foldl
a17 = HML.foldl
a19 = IM.foldlWithKey
a20 = IMS.foldlWithKey
a21 = GL.foldl1
a22 = L.foldl1
a23 = VU.foldl1
a24 = HML.foldlWithKey
