{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Hopinion.FactsSpec (spec) where

import Data.Char (isAlphaNum, isUpper)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Check.Package.GenValidInGenPackage (Generators)
import Hopinion.Check.Project.GenValidSpecPerGenValid (Obligations)
import Hopinion.Facts
import Hopinion.Facts.Gen ()
import Hopinion.Rule.Id
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  describe "RuleId" $ do
    genValidSpec @RuleId
    jsonSpec @RuleId
    it "round trips through its text" $
      forAllValid $ \r ->
        parseRuleId (ruleIdText r) `shouldBe` Just r
    -- A suppression is @[allow:RuleId] reason@, and the bracket is meant to be
    -- able to grow a second colon-separated field later. That only stays
    -- possible while no rule id contains a colon of its own.
    it "is PascalCase, so a rule id can never be mistaken for anything else" $
      forAllValid $ \r ->
        ruleIdText r `shouldSatisfy` isPascalCase
    it "contains no colon, leaving the second colon free for later" $
      forAllValid $ \r ->
        ruleIdText r `shouldSatisfy` not . T.isInfixOf ":"
  describe "Level" $ do
    genValidSpec @Level
    jsonSpec @Level
  describe "Class" $ do
    genValidSpec @Class
    jsonSpec @Class
  describe "GuideRef" $ do
    genValidSpec @GuideRef
    jsonSpec @GuideRef
  describe "RelPath" $ do
    genValidSpec @RelPath
    jsonSpec @RelPath
  describe "ModuleKey" $ do
    genValidSpec @ModuleKey
    jsonSpec @ModuleKey
  describe "DeclName" $ do
    genValidSpec @DeclName
    jsonSpec @DeclName
  describe "PackageName" $ do
    genValidSpec @PackageName
    jsonSpec @PackageName
  describe "TypeHead" $ do
    genValidSpec @TypeHead
    jsonSpec @TypeHead
  describe "NonEmptyText" $ do
    genValidSpec @NonEmptyText
    jsonSpec @NonEmptyText
  describe "Position" $ do
    genValidSpec @Position
    jsonSpec @Position
  describe "Span" $ do
    genValidSpec @Span
    jsonSpec @Span
  describe "ScopeKey" $ do
    genValidSpec @ScopeKey
    jsonSpec @ScopeKey
  describe "ComponentKind" $ do
    genValidSpec @ComponentKind
    jsonSpec @ComponentKind
  describe "ParseOutcome" $ do
    genValidSpec @ParseOutcome
    jsonSpec @ParseOutcome
  describe "DeclKind" $ do
    genValidSpec @DeclKind
    jsonSpec @DeclKind
  describe "DeclFact" $ do
    genValidSpec @DeclFact
    jsonSpec @DeclFact
  describe "InstanceOrigin" $ do
    genValidSpec @InstanceOrigin
    jsonSpec @InstanceOrigin
  describe "InstanceFact" $ do
    genValidSpec @InstanceFact
    jsonSpec @InstanceFact
  describe "CommentStyle" $ do
    genValidSpec @CommentStyle
    jsonSpec @CommentStyle
  describe "Attachment" $ do
    genValidSpec @Attachment
    jsonSpec @Attachment
  describe "CommentFact" $ do
    genValidSpec @CommentFact
    jsonSpec @CommentFact
  describe "AnnotationPrecision" $ do
    genValidSpec @AnnotationPrecision
    jsonSpec @AnnotationPrecision
  describe "Reason" $ do
    genValidSpec @Reason
    jsonSpec @Reason
  describe "AnnotationFact" $ do
    genValidSpec @AnnotationFact
    jsonSpec @AnnotationFact
  describe "AnnotationProblem" $ do
    genValidSpec @AnnotationProblem
    jsonSpec @AnnotationProblem
  describe "TypeAppFact" $ do
    genValidSpec @TypeAppFact
    jsonSpec @TypeAppFact
  describe "TemplateHaskellUse" $ do
    genValidSpec @TemplateHaskellUse
    jsonSpec @TemplateHaskellUse
  describe "ModuleFacts" $ do
    genValidSpec @ModuleFacts
    jsonSpec @ModuleFacts
  describe "Generators" $ do
    genValidSpec @Generators
    jsonSpec @Generators
  describe "Obligations" $ do
    genValidSpec @Obligations
    jsonSpec @Obligations
  describe "PackageRole" $ do
    genValidSpec @PackageRole
    jsonSpec @PackageRole
  describe "FormatVersion" $ do
    genValidSpec @FormatVersion
    jsonSpec @FormatVersion
  describe "ToolVersion" $ do
    genValidSpec @ToolVersion
    jsonSpec @ToolVersion
  describe "PackageFacts" $ do
    genValidSpec @PackageFacts
    jsonSpec @PackageFacts
  describe "GenPackage" $ genValidSpec @GenPackage
  describe "PackagePair" $ genValidSpec @PackagePair

isPascalCase :: Text -> Bool
isPascalCase t = case T.uncons t of
  Nothing -> False
  Just (c, rest) -> isUpper c && T.all (\x -> isAlphaNum x || x == '_') rest
