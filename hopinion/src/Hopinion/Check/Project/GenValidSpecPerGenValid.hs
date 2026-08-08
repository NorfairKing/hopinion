{-# LANGUAGE OverloadedStrings #-}

-- | [check:ref GenValidSpecPerGenValid]
module Hopinion.Check.Project.GenValidSpecPerGenValid (rule) where

import Data.List (partition)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Index
import Hopinion.Rule
import Hopinion.Rule.Id

rule :: Rule
rule =
  Rule
    { ruleId = TestGenValidSpecPerGenValid,
      ruleLevel = LevelProject,
      ruleClass = ClassRatchet,
      ruleGuide = GuideRef "testing.md" "For every GenValid instance, have a genValidSpec @FooBar",
      ruleText =
        "A GenValid instance creates an obligation: genValidSpec @T must be called\
        \ in the test suite of that package's gen package.",
      ruleImpl = ImplProject check
    }

obligationClass :: Text
obligationClass = "GenValid"

obligationCombinator :: Text
obligationCombinator = "genValidSpec"

check :: ProjectIndex -> CheckResult
check index = mconcat (map perPackage (M.elems (projectIndexPackages index)))
  where
    perPackage :: PackageFacts -> CheckResult
    perPackage pf =
      let libModules = [m | m <- packageFactsModules pf, moduleFactsComponent m == ComponentLib]
          (splicing, readable) = partitionBySplicing libModules
       in mconcat (map (abstain AbstainedTemplateHaskell . moduleSpan) splicing)
            <> case testHomeOf index pf of
              NoGenPackage ->
                -- The obligation would fire at every instance in a package with
                -- nowhere to put the test, so report the missing container once
                -- instead.
                if all (null . instancesOf) readable
                  then noResult
                  else abstain AbstainedNoGenPackage (packageSpan pf)
              GenPackage gen ->
                let tested = testedTypes (projectIndexTestModules index gen)
                 in findingsResult (concatMap (unmetIn tested) readable)

    -- Splicing modules first, the rest second. A closed two-constructor type
    -- means this is a partition rather than a filter and its complement.
    partitionBySplicing :: [ModuleFacts] -> ([ModuleFacts], [ModuleFacts])
    partitionBySplicing =
      partition ((== UsesTemplateHaskell) . moduleFactsTemplateHaskell)

    unmetIn :: S.Set TypeHead -> ModuleFacts -> [Finding]
    unmetIn tested mf =
      [ Finding
          { findingRule = TestGenValidSpecPerGenValid,
            findingScope = instanceFactScope i,
            findingSpan = instanceFactSpan i,
            findingMessage =
              T.pack
                ( unwords
                    [ "No",
                      T.unpack obligationCombinator,
                      "@" ++ T.unpack (typeHeadText (instanceFactType i)),
                      "anywhere in the matching gen package's test suite."
                    ]
                )
          }
      | i <- instancesOf mf,
        not (S.member (instanceFactType i) tested)
      ]

    abstain :: AbstentionReason -> Span -> CheckResult
    abstain reason sp =
      CheckResult
        { checkResultFindings = [],
          checkResultAbstentions =
            [ Abstention
                { abstentionRule = TestGenValidSpecPerGenValid,
                  abstentionSpan = sp,
                  abstentionReason = reason
                }
            ]
        }

instancesOf :: ModuleFacts -> [InstanceFact]
instancesOf mf = [i | i <- moduleFactsInstances mf, instanceFactClass i == obligationClass]

-- | The head type constructor with applied arguments dropped, so
-- @genValidSpec \@(Allowed (Set Int))@ satisfies the obligation arising from
-- @instance GenValid (Allowed a)@.
testedTypes :: [ModuleFacts] -> S.Set TypeHead
testedTypes mfs =
  S.fromList
    [ typeAppFactHead ta
    | mf <- mfs,
      ta <- moduleFactsTypeApps mf,
      typeAppFactFunction ta == obligationCombinator
    ]

-- | The package's cabal file, which is where a reader would look for the gen
-- package that is not there.
packageSpan :: PackageFacts -> Span
packageSpan pf =
  wholeFileSpan (packageFactsCabal pf)
