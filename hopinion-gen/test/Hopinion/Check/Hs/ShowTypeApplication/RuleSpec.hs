{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Hopinion.Check.Hs.ShowTypeApplication.RuleSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Text as T
import Hopinion.Check.Hs.ShowTypeApplication.Rule
import Hopinion.Facts.Component (ComponentKind (..))
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Report (complaintsFindings)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Run (factsForSource, runModuleLayer)
import Path (relfile)
import Test.Syd
import Text.Colour (TerminalCapabilities (..), renderChunksText)

spec :: Spec
spec =
  describe "withShowFunctions" $ do
    it "puts a rule over other functions in place of the shipped one, which is still a set" $
      case ruleSet (withShowFunctions ("tshow" :| []) builtinRules) [] of
        Right rs -> map ruleId (ruleSetRules rs) `shouldBe` map ruleId builtinRules
        Left err -> expectationFailure (T.unpack (renderChunksText WithoutColours (renderRuleSetError err)))

    it "adds the rule to a list that does not have it" $
      map ruleId (withShowFunctions ("tshow" :| []) []) `shouldBe` [RuleId "HsShowTypeApplication"]

    it "reports the functions it was given in place of the defaults" $ do
      rs <- case ruleSet (withShowFunctions ("tshow" :| []) builtinRules) [] of
        Right rs -> pure rs
        Left err -> expectationFailure (T.unpack (renderChunksText WithoutColours (renderRuleSetError err)))
      ctx <-
        factsForSource
          rs
          [relfile|src/Fixture.hs|]
          []
          ComponentKindLib
          "module Fixture where\n\ndescribe :: Int -> Text\ndescribe n = tshow n\n\nplain :: Int -> String\nplain n = show n\n"
      let ref =
            ModuleRef
              { moduleRefComponent = ComponentName "lib",
                moduleRefModule = ModuleKey "src/Fixture.hs"
              }
      [f | f <- complaintsFindings (runModuleLayer rs ctx), findingRule f == RuleId "HsShowTypeApplication"]
        `shouldBe` [ Finding
                       { findingRule = RuleId "HsShowTypeApplication",
                         findingFix = Nothing,
                         findingScope = ScopeKeyOfDecl ref (DeclName "describe"),
                         findingSpan =
                           Span
                             { spanFile = [relfile|src/Fixture.hs|],
                               spanStart =
                                 Position
                                   { positionLine = 4,
                                     positionCol = 14
                                   },
                               spanEnd =
                                 Position
                                   { positionLine = 4,
                                     positionCol = 19
                                   }
                             },
                         findingMessage = "A use of tshow without a type application."
                       }
                   ]

    it "reads a function it is given with a qualifier by its name alone, which is what a use is matched on" $ do
      rs <- case ruleSet (withShowFunctions ("Data.Text.tshow" :| []) builtinRules) [] of
        Right rs -> pure rs
        Left err -> expectationFailure (T.unpack (renderChunksText WithoutColours (renderRuleSetError err)))
      ctx <-
        factsForSource
          rs
          [relfile|src/Fixture.hs|]
          []
          ComponentKindLib
          "module Fixture where\n\ndescribe :: Int -> Text\ndescribe n = tshow n\n\nplain :: Int -> String\nplain n = show n\n"
      let ref =
            ModuleRef
              { moduleRefComponent = ComponentName "lib",
                moduleRefModule = ModuleKey "src/Fixture.hs"
              }
      [f | f <- complaintsFindings (runModuleLayer rs ctx), findingRule f == RuleId "HsShowTypeApplication"]
        `shouldBe` [ Finding
                       { findingRule = RuleId "HsShowTypeApplication",
                         findingFix = Nothing,
                         findingScope = ScopeKeyOfDecl ref (DeclName "describe"),
                         findingSpan =
                           Span
                             { spanFile = [relfile|src/Fixture.hs|],
                               spanStart =
                                 Position
                                   { positionLine = 4,
                                     positionCol = 14
                                   },
                               spanEnd =
                                 Position
                                   { positionLine = 4,
                                     positionCol = 19
                                   }
                             },
                         findingMessage = "A use of tshow without a type application."
                       }
                   ]
