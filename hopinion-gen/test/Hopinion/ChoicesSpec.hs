{-# LANGUAGE OverloadedStrings #-}

module Hopinion.ChoicesSpec (spec) where

import Hopinion.Choices
import Hopinion.Rule.Id
import Test.Syd

spec :: Spec
spec = describe "parseChoices" $ do
  it "reads the rules a repository has decided against" $
    parseChoices "hopinion.yaml" "disabled-rules:\n  - CommentBareTodo\n"
      `shouldBe` Right (Choices {choicesDisabled = [RuleId "CommentBareTodo"]})

  -- A repository that has written the file and decided nothing yet has decided
  -- nothing, which is what it says. It used to be an Aeson exception about
  -- encountering Null.
  it "reads a file holding nothing as nothing decided" $
    parseChoices "hopinion.yaml" "" `shouldBe` Right noChoices

  it "reads a file holding only comments as nothing decided" $
    parseChoices "hopinion.yaml" "# nothing yet\n" `shouldBe` Right noChoices

  it "reads an empty list as nothing decided" $
    parseChoices "hopinion.yaml" "disabled-rules: []\n" `shouldBe` Right noChoices

  -- The one that used to pass in silence. A key nobody has heard of is a rule
  -- the writer believes is off and that every run still makes, which is exactly
  -- what a name that is not a rule id would be, one line up.
  it "refuses a key it does not know, rather than ignoring it" $
    parseChoices "hopinion.yaml" "disabled_rules:\n  - CommentBareTodo\n"
      `shouldBe` Left
        "hopinion.yaml sets disabled_rules, which mean nothing here. A setting this \
        \file does not know is a decision nothing acts on, so it is refused rather \
        \than ignored. It knows: disabled-rules"

  it "refuses something that is not a set of settings" $
    parseChoices "hopinion.yaml" "- CommentBareTodo\n"
      `shouldBe` Left "hopinion.yaml holds something that is not a set of settings."

  it "refuses a name that is not a rule id" $
    parseChoices "hopinion.yaml" "disabled-rules:\n  - not an id\n"
      `shouldSatisfy` either (const True) (const False)
