-- | How to derive an instance in place of one written out, which is what the
-- rules that ask for a derived instance tell a finding to do.
module Hopinion.Check.Derive
  ( Strategy (..),
    derivingOf,
  )
where

import qualified Data.Text as T
import Hopinion.Facts.Decl
import Hopinion.Facts.Module
import Hopinion.Facts.Name

-- | How a newtype derives the class.
--
-- Through its field only where that gives the same instance as deriving it
-- for the newtype itself: it does for Eq and Ord, and does not for Show and
-- Read, whose stock instances write the constructor.
data Strategy
  = StrategyNewtypeThroughField
  | StrategyStock

-- | The deriving that replaces an instance of this class for this type, as
-- the end of a sentence that starts with what to replace.
--
-- A type this module declares derives it in a deriving clause of its own
-- declaration, and any other type in a standalone deriving declaration, which
-- is the only way to derive an instance away from the type.
derivingOf :: Strategy -> ModuleContext -> T.Text -> TypeHead -> String
derivingOf strategy ctx cls th =
  let className = T.unpack cls
      typeName = T.unpack (unTypeHead th)
      declaredAs :: [DeclKind]
      declaredAs =
        [ declFactKind d
        | d <- moduleContextDecls ctx,
          unDeclName (declFactName d) == unTypeHead th
        ]
      clause :: String -> String
      clause keyword =
        unwords
          [ concat ["`deriving ", keyword, " (", className, ")`"],
            "on the declaration of",
            concat ["`", typeName, "`,"],
            "and turn on DerivingStrategies if the module does not have it."
          ]
      standalone :: String
      standalone =
        unwords
          [ concat ["`deriving stock instance ", className, " ", typeName, "`,"],
            "and turn on StandaloneDeriving and DerivingStrategies if the module does not have them."
          ]
   in if DeclKindNewtype `elem` declaredAs
        then case strategy of
          StrategyNewtypeThroughField -> clause "newtype"
          StrategyStock -> clause "stock"
        else
          if DeclKindData `elem` declaredAs
            then clause "stock"
            else standalone
