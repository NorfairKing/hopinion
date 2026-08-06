{-# LANGUAGE OverloadedStrings #-}

-- | [check:ref GenValidInGenPackage]
module Hopinion.Check.Package.GenValidInGenPackage (rule) where

import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id

rule :: Rule
rule =
  Rule
    { ruleId = HsGenValidInGenPackage,
      ruleLevel = LevelPackage,
      ruleClass = ClassError,
      ruleGuide = GuideRef "haskell-style.md" "Put generators (like GenValid instances) in the <package>-gen package",
      ruleText =
        "A GenValid instance in a package's own library gets compiled into the\
        \ executable. Move it to the matching -gen package.",
      ruleImpl = ImplPackage check
    }

check :: PackageFacts -> CheckResult
check pf
  | packageFactsRole pf == RoleGen = noResult
  | otherwise =
      findingsResult
        [ Finding
            { findingRule = HsGenValidInGenPackage,
              findingScope = instanceFactScope i,
              findingSpan = instanceFactSpan i,
              findingMessage = "A GenValid instance outside a -gen package."
            }
          | mf <- packageFactsModules pf,
            moduleFactsComponent mf == ComponentLib,
            -- One finding per module rather than per instance: the fix is to
            -- move the module's generators, not each instance separately.
            i <- take 1 (generatorInstances mf)
        ]

generatorInstances :: ModuleFacts -> [InstanceFact]
generatorInstances mf = [i | i <- moduleFactsInstances mf, instanceFactClass i == "GenValid"]
