{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

-- | [check:ref GenValidSpecPerGenValid]
module Hopinion.Check.Project.GenValidSpecPerGenValid (rule, Obligations (..)) where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.List (partition)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity (Validity)
import GHC.Generics (Generic)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id

rule :: Rule
rule =
  Rule
    { ruleId = TestGenValidSpecPerGenValid,
      ruleClass = ClassRatchet,
      ruleGuide = GuideRef "testing.md" "For every GenValid instance, have a genValidSpec @FooBar",
      ruleText =
        "A GenValid instance creates an obligation: genValidSpec @T must be called\
        \ in the test suite of that package's gen package.",
      ruleImpl =
        ProjectRule
          ProjectCheck
            { projectCheckCodec = codec,
              projectCheckCarry = obligationsIn,
              projectCheckFindings = check
            }
    }

obligationClass :: Text
obligationClass = "GenValid"

obligationCombinator :: Text
obligationCombinator = "genValidSpec"

-- | Both halves of the obligation, as one module has them: the instances that
-- make one, and the calls that meet one.
--
-- Whether the module splices belongs here too. It is the reason this rule
-- abstains rather than a property of the module anyone else asks about, and a
-- fact only one rule reads belongs to that rule.
data Obligations = Obligations
  { obligationsMade :: ![InstanceFact],
    obligationsMet :: ![TypeHead],
    obligationsSplices :: !TemplateHaskellUse
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Obligations)

instance Validity Obligations

instance HasCodec Obligations where
  codec =
    object "Obligations" $
      Obligations
        <$> optionalFieldWithOmittedDefault "made" [] "GenValid instances in this module" .= obligationsMade
        <*> optionalFieldWithOmittedDefault "met" [] "types this module calls the combinator on" .= obligationsMet
        <*> optionalFieldWithOmittedDefault "splices" NoTemplateHaskell "whether the module splices" .= obligationsSplices

obligationsIn :: ModuleContext -> Obligations
obligationsIn ctx =
  Obligations
    { obligationsMade = [i | i <- moduleContextInstances ctx, instanceFactClass i == obligationClass],
      obligationsMet =
        [ typeAppFactHead ta
        | ta <- moduleContextTypeApps ctx,
          typeAppFactFunction ta == obligationCombinator
        ],
      obligationsSplices = moduleContextTemplateHaskell ctx
    }

check :: ProjectView Obligations -> CheckResult
check view = mconcat (map perPackage (projectViewPackages view))
  where
    perPackage :: PackageView Obligations -> CheckResult
    perPackage pv =
      let libModules = [m | m <- packageViewModules pv, carriedComponent m == ComponentLib]
          (splicing, readable) = partitionBySplicing libModules
       in mconcat (map (abstain AbstainedTemplateHaskell . wholeFileSpan . carriedPath) splicing)
            <> case testHomeIn view pv of
              NoGenPackage ->
                -- The obligation would fire at every instance in a package with
                -- nowhere to put the test, so report the missing container once
                -- instead, against the cabal file where a reader would look for
                -- the gen package that is not there.
                if all (null . obligationsMade . carriedFacts) readable
                  then noResult
                  else abstain AbstainedNoGenPackage (wholeFileSpan (packageViewCabal pv))
              GenPackage gen ->
                let tested = testedTypes view gen
                 in findingsResult (concatMap (unmetIn tested) readable)

    -- Splicing modules first, the rest second. A closed two-constructor type
    -- means this is a partition rather than a filter and its complement.
    partitionBySplicing ::
      [Carried Obligations] ->
      ([Carried Obligations], [Carried Obligations])
    partitionBySplicing =
      partition ((== UsesTemplateHaskell) . obligationsSplices . carriedFacts)

    unmetIn :: S.Set TypeHead -> Carried Obligations -> [Finding]
    unmetIn tested m =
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
      | i <- obligationsMade (carriedFacts m),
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

-- | The head type constructor with applied arguments dropped, so
-- @genValidSpec \@(Allowed (Set Int))@ satisfies the obligation arising from
-- @instance GenValid (Allowed a)@.
testedTypes :: ProjectView Obligations -> PackageName -> S.Set TypeHead
testedTypes view gen =
  S.fromList
    [ head'
    | pv <- projectViewPackages view,
      packageViewName pv == gen,
      m <- packageViewModules pv,
      carriedComponent m == ComponentTest,
      head' <- obligationsMet (carriedFacts m)
    ]

-- | Where the test satisfying an obligation from this package must live. A gen
-- package tests itself; a main package is tested by its gen package, and a main
-- package with no gen package has nowhere for the test to go.
testHomeIn :: ProjectView a -> PackageView a -> GenPackage
testHomeIn view pv =
  case packageViewRole pv of
    RoleGen -> GenPackage (packageViewName pv)
    RoleMain ->
      case [ packagePairGen pair
           | pair <- projectViewPairs view,
             packagePairMain pair == packageViewName pv
           ] of
        (g : _) -> g
        [] -> NoGenPackage
