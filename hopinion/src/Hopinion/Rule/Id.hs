{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Rule identity, separated from the rules themselves so that facts and
-- annotations can name a rule without depending on any check.
module Hopinion.Rule.Id
  ( RuleId (..),
    parseRuleId,
    Level (..),
    levelText,
    Class (..),
    classText,
    GuideRef (..),
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.Char (isAlphaNum, isUpper)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | What a rule is called: what a suppression names, what a report prints, and
-- what @explain@ is asked about.
--
-- Open, and that is the point. A repository runs this tool's rules plus rules
-- of its own, so what makes an id real cannot be that this module listed it. It
-- is that some rule in the set being run answers to it, which
-- 'Hopinion.Rule.useOf' is the question for.
--
-- The shape is still closed, which is what keeps it a name rather than a
-- string, and 'Validity' is what says the shape. A rule writes its own id as a
-- literal and 'Hopinion.Rule.ruleSet' refuses a malformed one; 'parseRuleId' is
-- for text from outside.
newtype RuleId = RuleId {ruleIdText :: Text}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec RuleId)

-- | PascalCase, and no colon.
--
-- A suppression is @[allow:RuleId] reason@, and the bracket is meant to be able
-- to grow a second colon-separated field later, which stays possible only while
-- no id holds a colon of its own. PascalCase because an id is what a reader
-- types, and one shape for all of them is one fewer thing to remember.
--
-- Said here rather than asserted of a fixed list, because a rule a repository
-- adds has to be held to the same shape as one that ships.
instance Validity RuleId where
  validate rid@(RuleId t) =
    mconcat
      [ genericValidate rid,
        declare "the id is not empty" (not (T.null t)),
        declare "the id starts with an upper-case letter" (maybe False (isUpper . fst) (T.uncons t)),
        declare
          "the rest of the id is alphanumeric or an underscore"
          (T.all (\c -> isAlphaNum c || c == '_') (T.drop 1 t))
      ]

-- | An id from the text it is written as, or nothing when that text is not one.
--
-- Syntax only. Whether a rule of this name exists is a different question with
-- a different answer for every repository, and 'Hopinion.Rule.useOf' is where
-- it is asked.
parseRuleId :: Text -> Maybe RuleId
parseRuleId t = let rid = RuleId t in if isValid rid then Just rid else Nothing

instance HasCodec RuleId where
  codec =
    named "RuleId" $
      bimapCodec
        (maybe (Left "not a rule id") Right . parseRuleId)
        ruleIdText
        codec

data Level
  = LevelModule
  | LevelPackage
  | LevelProject
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Level)

instance Validity Level

levelText :: Level -> Text
levelText = \case
  LevelModule -> "module"
  LevelPackage -> "package"
  LevelProject -> "project"

instance HasCodec Level where
  codec =
    named "Level" $
      stringConstCodec ((LevelModule, "module") :| [(LevelPackage, "package"), (LevelProject, "project")])

-- | The confidence gate a rule cleared before it shipped, which @list-rules@
-- prints and nothing else acts on.
--
-- Not a runtime setting. Every finding fails the run whatever this says, and a
-- repository that does not want a rule's findings turns the rule off in its own
-- file rather than asking for a quieter kind of failure.
--
-- 'ClassError' is a rule whose findings were all genuine on the corpus.
-- 'ClassRatchet' is one with real findings a repository will suppress at
-- adoption and pay down after. 'ClassWarn' is one whose false positive rate has
-- not been measured or is too high, which is why nothing that ships carries it.
data Class
  = ClassError
  | ClassWarn
  | ClassRatchet
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Class)

instance Validity Class

classText :: Class -> Text
classText = \case
  ClassError -> "error"
  ClassWarn -> "warn"
  ClassRatchet -> "ratchet"

instance HasCodec Class where
  codec =
    named "Class" $
      stringConstCodec ((ClassError, "error") :| [(ClassWarn, "warn"), (ClassRatchet, "ratchet")])

-- | Where in the standards a rule comes from. The guide files live in the
-- home-manager store, so this is a citation rather than a resolvable path.
data GuideRef = GuideRef
  { guideRefFile :: !Text,
    guideRefSection :: !Text
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec GuideRef)

instance Validity GuideRef

instance HasCodec GuideRef where
  codec =
    object "GuideRef" $
      GuideRef
        <$> requiredField "file" "the guide file the rule comes from" .= guideRefFile
        <*> requiredField "section" "the sentence or heading in that file" .= guideRefSection
