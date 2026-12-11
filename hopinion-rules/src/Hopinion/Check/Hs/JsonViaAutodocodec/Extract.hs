{-# LANGUAGE LambdaCase #-}

module Hopinion.Check.Hs.JsonViaAutodocodec.Extract
  ( encodingInstancesOf,
    derivingSplicesOf,
  )
where

import Data.Text (Text)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Hs.JsonViaAutodocodec.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Instance
import Hopinion.Facts.Module
import Hopinion.Facts.Name

-- | Every instance of one of these classes the module writes or derives, given
-- each class with the via type autodocodec provides for it.
encodingInstancesOf :: [(Text, TypeHead)] -> ModuleContext -> [EncodingInstance]
encodingInstancesOf wrappers ctx =
  [ EncodingInstance
      { encodingInstanceFact = inst,
        encodingInstanceOrigin = encodingOriginOf wrapper (instanceFactOrigin inst)
      }
  | inst <- moduleContextInstances ctx,
    Just wrapper <- [lookup (instanceFactClass inst) wrappers]
  ]

-- | Enumerated rather than matched with a catch-all, so that a further origin
-- has to be placed on one side or the other here.
--
-- A standalone deriving declaration without a via type derives anyclass or
-- newtype, and neither of those goes through the codec.
encodingOriginOf :: TypeHead -> InstanceOrigin -> EncodingOrigin
encodingOriginOf wrapper = \case
  InstanceOriginInstanceDecl _ -> EncodingOriginWrittenOut
  InstanceOriginDerivingVia via ->
    if via == wrapper
      then EncodingOriginCodec
      else EncodingOriginDerivedWithoutCodec
  InstanceOriginStandaloneDeriving -> EncodingOriginDerivedWithoutCodec
  InstanceOriginDerivingStock -> EncodingOriginDerivedWithoutCodec
  InstanceOriginDerivingNewtype -> EncodingOriginDerivedWithoutCodec
  InstanceOriginDerivingAnyclass -> EncodingOriginDerivedWithoutCodec
  InstanceOriginDerivingUnspecified -> EncodingOriginDerivedWithoutCodec

-- | Every use of a variable with one of these names, wherever it is, which for
-- a Template Haskell function is a splice or the code that builds one.
derivingSplicesOf :: [Text] -> ModuleContext -> [LHsExpr GhcPs] -> [DerivingSplice]
derivingSplicesOf names ctx exprs =
  [ DerivingSplice
      { derivingSpliceFunction = name,
        derivingSpliceSpan = sp,
        derivingSpliceScope = declScopeOf (moduleContextRef ctx) (moduleContextDecls ctx) sp
      }
  | le <- exprs,
    HsVar _ n <- [unLoc le],
    let name = rdrText (unLoc n),
    name `elem` names,
    let sp = spanOfSrcSpan (moduleContextPath ctx) (getLocA le)
  ]
