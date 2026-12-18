{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Hopinion.FactsSpec (spec) where

import Data.Char (isAlphaNum, isUpper)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Check.Hs.FileExistenceToctou.Fact
import Hopinion.Check.Hs.LambdaCase.Fact
import Hopinion.Check.Hs.NoFilePath.Fact
import Hopinion.Check.Hs.NoSemigroupOnText.Fact
import Hopinion.Check.Hs.NoStringError.Fact
import Hopinion.Check.Hs.TestOneSpecPerFile.Fact
import Hopinion.Check.Obligation.Fact
import Hopinion.Check.Package.AppOnlyMain.Fact
import Hopinion.Check.Package.NoPartialDivision.Fact
import Hopinion.Check.ProseError.Fact
import Hopinion.Comment
import Hopinion.Facts.Component
import Hopinion.Facts.Decl
import Hopinion.Facts.Gen ()
import Hopinion.Facts.Instance
import Hopinion.Facts.Name
import Hopinion.Facts.Outcome
import Hopinion.Facts.Package
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression
import Hopinion.Facts.Version
import Hopinion.Rule.Id
import Path (relfile)
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson
import Test.Syd.Validity.Persist

spec :: Spec
spec = do
  describe "RuleId" $ do
    genValidSpec @RuleId
    persistSpec @RuleId
    jsonSpec @RuleId
    it "round trips through its text" $
      forAllValid $ \r ->
        parseRuleId (unRuleId r) `shouldBe` Just r
    -- A suppression is @[allow:RuleId] reason@, and the bracket is meant to be
    -- able to grow a second colon-separated field later. That only stays
    -- possible while no rule id contains a colon of its own.
    it "is PascalCase, so a rule id can never be mistaken for anything else" $
      forAllValid $ \r ->
        let isPascalCase :: Text -> Bool
            isPascalCase t = case T.uncons t of
              Nothing -> False
              Just (c, rest) -> isUpper c && T.all (\x -> isAlphaNum x || x == '_') rest
         in unRuleId r `shouldSatisfy` isPascalCase
    it "contains no colon, leaving the second colon free for later" $
      forAllValid $ \r ->
        unRuleId r `shouldSatisfy` not . T.isInfixOf ":"
  describe "Level" $ do
    genValidSpec @Level
  describe "ModuleKey" $ do
    genValidSpec @ModuleKey
    persistSpec @ModuleKey
    jsonSpec @ModuleKey
  describe "moduleIsWithin" $ do
    it "holds for the root itself" $
      forAllValid $ \root ->
        moduleIsWithin root (ModuleKey root) `shouldBe` True
    it "holds for a module below the root" $
      forAllValid $ \root ->
        forAllValid $ \below ->
          moduleIsWithin root (ModuleKey (T.concat [root, ".", below])) `shouldBe` True
    it "does not hold for a module that only starts with the root's letters" $
      moduleIsWithin "Options.Applicative" (ModuleKey "Options.ApplicativeLike") `shouldBe` False
    it "does not hold for the root's parent" $
      moduleIsWithin "Options.Applicative" (ModuleKey "Options") `shouldBe` False
  describe "moduleFileOf" $ do
    it "puts each component of a module's name but the last in a directory of its own" $
      moduleFileOf (ModuleKey "Hopinion.Facts.Name") `shouldBe` Just [relfile|Hopinion/Facts/Name|]
    it "puts a module outside any hierarchy at the root" $
      moduleFileOf (ModuleKey "Main") `shouldBe` Just [relfile|Main|]
    it "is nothing for a name with an empty component" $
      moduleFileOf (ModuleKey "Hopinion..Name") `shouldBe` Nothing
  describe "DeclName" $ do
    genValidSpec @DeclName
    persistSpec @DeclName
    jsonSpec @DeclName
  describe "PackageName" $ do
    genValidSpec @PackageName
    persistSpec @PackageName
    jsonSpec @PackageName
  describe "TypeHead" $ do
    genValidSpec @TypeHead
    persistSpec @TypeHead
  describe "NonEmptyText" $ do
    genValidSpec @NonEmptyText
    jsonSpec @NonEmptyText
  describe "Position" $ do
    genValidSpec @Position
    jsonSpec @Position
  describe "Span" $ do
    genValidSpec @Span
    persistSpec @Span
    jsonSpec @Span
    -- Every fact that points at code stores its span in one column as text, so
    -- this is the boundary the whole store crosses. A path may hold a colon or
    -- a space, which is why the numbers are written first and the rest of the
    -- text is the path.
    it "roundtrips through the text a fact stores it as" $
      forAllValid $ \sp ->
        parseSpan (spanText sp) `shouldBe` Just sp
  describe "ModuleRef" $ do
    genValidSpec @ModuleRef
    persistSpec @ModuleRef
    jsonSpec @ModuleRef
    -- A module's identity is one column, so that a query has nothing to compare
    -- but the whole of it. This is that column.
    it "roundtrips through the text a fact stores it as" $
      forAllValid $ \ref ->
        parseModuleRef (moduleRefText ref) `shouldBe` Just ref
  describe "ScopeKey" $ do
    genValidSpec @ScopeKey
    jsonSpec @ScopeKey
  describe "ComponentKind" $ do
    genValidSpec @ComponentKind
    persistSpec @ComponentKind
    -- The spelling a row stores is also the spelling @--component@ accepts, so
    -- this covers the flag and the column at once.
    it "roundtrips through the text a row stores it as" $
      forAllValid $ \k ->
        parseComponentKind (componentKindText k) `shouldBe` Just k
  describe "PackageRole" $
    -- Exhaustive rather than a property: there are two of them, and what this
    -- catches is two roles rendering to the same word, which is what a third
    -- one copied from a second would be. The store keys a package on its name
    -- and carries the role beside it, so a role that reads back as the other
    -- one is a gen package judged as a main one.
    it "roundtrips through the text a row stores it as" $
      mapM_
        (\r -> parsePackageRole (packageRoleText r) `shouldBe` Just r)
        [minBound .. maxBound :: PackageRole]

  describe "ComponentName" $ do
    genValidSpec @ComponentName
    jsonSpec @ComponentName
  describe "ParseOutcome" $ do
    genValidSpec @ParseOutcome
    persistSpec @ParseOutcome
    jsonSpec @ParseOutcome
  describe "DeclKind" $ do
    genValidSpec @DeclKind
  describe "DeclFact" $ do
    genValidSpec @DeclFact
  describe "ExportList" $ do
    genValidSpec @ExportList
  describe "InstanceMethods" $ do
    genValidSpec @InstanceMethods
  describe "InstanceOrigin" $ do
    genValidSpec @InstanceOrigin
  describe "InstanceFact" $ do
    genValidSpec @InstanceFact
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
    persistSpec @AnnotationFact
    jsonSpec @AnnotationFact
  describe "AnnotationProblem" $ do
    genValidSpec @AnnotationProblem
    jsonSpec @AnnotationProblem
  describe "TypeAppFact" $ do
    genValidSpec @TypeAppFact
  describe "ArgumentShape" $ do
    genValidSpec @ArgumentShape
  describe "CasedArgument" $ do
    genValidSpec @CasedArgument
  describe "StrayAppDecl" $ do
    genValidSpec @StrayAppDecl
  describe "NameFact" $ do
    genValidSpec @NameFact
  describe "ExistenceCheck" $ do
    genValidSpec @ExistenceCheck
  describe "DivisionForm" $ do
    genValidSpec @DivisionForm
    persistSpec @DivisionForm
  describe "LiteralDivisor" $ do
    genValidSpec @LiteralDivisor
    persistSpec @LiteralDivisor
  describe "LiteralProduct" $ do
    genValidSpec @LiteralProduct
    persistSpec @LiteralProduct
  describe "BindingScope" $ do
    genValidSpec @BindingScope
    persistSpec @BindingScope
  describe "DivisorLiteral" $ do
    genValidSpec @DivisorLiteral
  describe "ConcatOperand" $ do
    genValidSpec @ConcatOperand
  describe "ConcatChain" $ do
    genValidSpec @ConcatChain
  describe "ErrorType" $ do
    genValidSpec @ErrorType
  describe "ErrorSlot" $ do
    genValidSpec @ErrorSlot
  describe "ErrorDeclShape" $ do
    genValidSpec @ErrorDeclShape
  describe "ErrorDecl" $ do
    genValidSpec @ErrorDecl
  describe "TemplateHaskellUse" $ do
    genValidSpec @TemplateHaskellUse
    persistSpec @TemplateHaskellUse
    it "roundtrips through the text a row stores it as" $
      forAllValid $ \u ->
        parseTemplateHaskellUse (templateHaskellUseText u) `shouldBe` Just u
  describe "InstanceAuthor" $ do
    genValidSpec @InstanceAuthor
    persistSpec @InstanceAuthor
    it "roundtrips through the text a row stores it as" $
      forAllValid $ \a ->
        parseInstanceAuthor (instanceAuthorText a) `shouldBe` Just a
  describe "PackageRole" $ do
    genValidSpec @PackageRole
    persistSpec @PackageRole
    it "roundtrips through the text a row stores it as" $
      forAllValid $ \r ->
        parsePackageRole (packageRoleText r) `shouldBe` Just r
  describe "FormatVersion" $ do
    genValidSpec @FormatVersion
  describe "GenPackage" $ genValidSpec @GenPackage
