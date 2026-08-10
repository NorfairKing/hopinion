{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

-- | [check:ref GenValidInGenPackage]
module Hopinion.Check.Package.GenValidInGenPackage (rule, Generators (..)) where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.Validity (Validity)
import GHC.Generics (Generic)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id

rule :: Rule
rule =
  Rule
    { ruleId = HsGenValidInGenPackage,
      ruleClass = ClassError,
      ruleGuide = GuideRef "haskell-style.md" "Put generators (like GenValid instances) in the <package>-gen package",
      ruleText =
        "A GenValid instance in a package's own library gets compiled into the\
        \ executable. Move it to the matching -gen package.",
      ruleImpl =
        PackageRule
          PackageCheck
            { packageCheckCodec = codec,
              packageCheckCarry = generatorsIn,
              packageCheckFindings = check
            }
    }

-- | What this rule needs from a module it cannot see again: the generators in
-- it, and nothing else.
--
-- One is enough. The fix is to move the module's generators rather than each
-- instance separately, so the rule reports once per module and carrying the
-- rest would be carrying what nobody reads.
newtype Generators = Generators {generatorsFirst :: Maybe InstanceFact}
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Generators)

instance Validity Generators

instance HasCodec Generators where
  codec =
    object "Generators" $
      Generators
        <$> optionalField "first" "the first generator in the module, if it has one" .= generatorsFirst

generatorsIn :: ModuleContext -> Generators
generatorsIn ctx =
  Generators
    ( case [i | i <- moduleContextInstances ctx, instanceFactClass i == "GenValid"] of
        (i : _) -> Just i
        [] -> Nothing
    )

-- | A gen package is where generators belong, so it is the one package this
-- says nothing about.
check :: PackageView Generators -> CheckResult
check view
  | packageViewRole view == RoleGen = noResult
  | otherwise =
      findingsResult
        [ Finding
            { findingRule = HsGenValidInGenPackage,
              findingScope = instanceFactScope i,
              findingSpan = instanceFactSpan i,
              findingMessage = "A GenValid instance outside a -gen package."
            }
        | m <- packageViewModules view,
          carriedComponent m == ComponentLib,
          Just i <- [generatorsFirst (carriedFacts m)]
        ]
