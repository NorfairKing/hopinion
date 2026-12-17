{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.NewtypeNotSynonym.Rule (rule) where

import qualified Data.Text as T
import Hopinion.Check.Hs.NewtypeNotSynonym.Extract (scalarSynonymsOf)
import Hopinion.Check.Hs.NewtypeNotSynonym.Fact
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNewtypeNotSynonym",
      ruleText = "A domain scalar is a newtype, not a type synonym.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckFromSource check)
    }

check :: ModuleContext -> ParsedModule -> CheckResult
check mf parsed =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (fixFor ss),
          findingScope = scalarSynonymScope ss,
          findingSpan = scalarSynonymSpan ss,
          findingMessage =
            T.pack
              ( concat
                  [ unwords
                      [ "The type",
                        T.unpack (scalarSynonymName ss),
                        "is a synonym for",
                        T.unpack (scalarSynonymScalar ss)
                      ],
                    "."
                  ]
              )
        }
    | ss <- scalarSynonymsOf mf parsed
    ]

fixFor :: ScalarSynonym -> [String]
fixFor ss =
  let name = T.unpack (scalarSynonymName ss)
      scalar = T.unpack (scalarSynonymScalar ss)
      field = concat ["un", name]
      quoted :: String -> String
      quoted s = concat ["`", s, "`"]
   in [ unwords
          [ "Replace the synonym",
            quoted name,
            "with",
            concat
              [ quoted
                  ( unwords
                      ( ["newtype", name]
                          ++ map T.unpack (scalarSynonymParameters ss)
                          ++ ["=", name, concat ["{", field], "::", concat [scalar, "}"]]
                      )
                  ),
                ","
              ],
            "writing the field's type the way the synonym wrote it."
          ],
        "Derive the instances the code compares and shows it with: `deriving stock (Show, Eq, Ord)`.",
        "Derive `Num`, `Semigroup` or `IsString` with `deriving newtype` only where the code already relies on them.",
        unwords
          [ "Wrap a value in",
            quoted name,
            "where it enters the program, and unwrap it with",
            quoted field,
            "only where a library needs the",
            quoted scalar,
            "itself."
          ]
      ]
