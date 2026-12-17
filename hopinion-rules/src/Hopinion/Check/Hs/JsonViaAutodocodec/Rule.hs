{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.JsonViaAutodocodec.Rule (rule) where

import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Hs.JsonViaAutodocodec.Extract
import Hopinion.Check.Hs.JsonViaAutodocodec.Fact
import Hopinion.Facts.Instance
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsJsonViaAutodocodec",
      ruleText = "JSON and YAML instances are derived via Autodocodec from a HasCodec instance.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> CheckResult
check ctx _ exprs =
  findingsResult
    ( [ Finding
          { findingRule = ruleId rule,
            findingFix = Nothing,
            findingScope = instanceFactScope inst,
            findingSpan = instanceFactSpan inst,
            findingMessage =
              T.pack
                ( unwords
                    [ T.unpack (instanceFactClass inst),
                      T.unpack (unTypeHead (instanceFactType inst)),
                      concat [saying, "."]
                    ]
                )
          }
      | ei <- encodingInstancesOf codecWrappers ctx,
        let inst = encodingInstanceFact ei,
        Just saying <- [originSaying (encodingInstanceOrigin ei)]
      ]
        ++ [ Finding
               { findingRule = ruleId rule,
                 findingFix = Nothing,
                 findingScope = derivingSpliceScope ds,
                 findingSpan = derivingSpliceSpan ds,
                 findingMessage =
                   T.pack
                     ( unwords
                         [ "JSON instances written by",
                           concat [T.unpack (derivingSpliceFunction ds), "."]
                         ]
                     )
               }
           | ds <- derivingSplicesOf jsonDerivers ctx exprs
           ]
    )

-- | What a finding says about an instance, for the origins that are one.
originSaying :: EncodingOrigin -> Maybe String
originSaying = \case
  EncodingOriginCodec -> Nothing
  EncodingOriginWrittenOut -> Just "is written out"
  EncodingOriginDerivedWithoutCodec -> Just "is derived without Autodocodec"

-- | The classes autodocodec provides instances of, each with the type to
-- derive it via.
--
-- Not ToJSONKey and FromJSONKey: autodocodec has no codec for keys, and its
-- own codec for a map asks for those two instances from aeson.
codecWrappers :: [(Text, TypeHead)]
codecWrappers =
  [ ("ToJSON", TypeHead "Autodocodec"),
    ("FromJSON", TypeHead "Autodocodec"),
    ("ToYaml", TypeHead "AutodocodecYaml")
  ]

-- | The Template Haskell functions in aeson that write ToJSON and FromJSON
-- instances.
jsonDerivers :: [Text]
jsonDerivers =
  [ "deriveJSON",
    "deriveToJSON",
    "deriveFromJSON"
  ]
