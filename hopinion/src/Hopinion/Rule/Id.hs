{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Rule identity, separated from the rules themselves so that facts and
-- annotations can name a rule without depending on any check.
module Hopinion.Rule.Id
  ( RuleId (..),
    allRuleIds,
    ruleIdText,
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
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | A closed enum, so that registry completeness is a compile-time property and
-- an annotation naming an unknown rule fails to parse.
data RuleId
  = CommentBareTodo
  | HsGenValidInGenPackage
  | TestGenValidSpecPerGenValid
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec RuleId)

instance Validity RuleId

allRuleIds :: [RuleId]
allRuleIds = [minBound .. maxBound]

-- | PascalCase, and no colon, so that a suppression can grow a second
-- colon-separated field later without the id ever being where the ambiguity
-- lands.
--
-- The text is the constructor's own name, which keeps the closed enum visible
-- at every site that names a rule, so it is the constructor's own name rather
-- than a table repeating it. A table would be a hundred and twenty-five lines
-- whose only job is to stay identical to the line above them, and the first one
-- to drift would rename an id that people have written into their suppressions.
--
-- This is the one place the derived 'Show' is load-bearing rather than
-- diagnostic. Renaming a constructor renames the id, deliberately: the id is
-- what a suppression names, so the rename is a change to a published name and
-- the self-weeding reports every suppression left behind.
ruleIdText :: RuleId -> Text
ruleIdText = T.pack . show

parseRuleId :: Text -> Maybe RuleId
parseRuleId t = lookup t [(ruleIdText r, r) | r <- allRuleIds]

-- Rule ids key the per-rule facts in the envelope, so they are object keys as
-- well as values.
instance JSON.ToJSONKey RuleId where
  toJSONKey = JSON.toJSONKeyText ruleIdText

instance JSON.FromJSONKey RuleId where
  fromJSONKey =
    JSON.FromJSONKeyTextParser
      (\t -> maybe (fail (unwords ["Unknown rule id:", T.unpack t])) pure (parseRuleId t))

instance HasCodec RuleId where
  codec =
    named "RuleId" $
      bimapCodec
        ( \t ->
            case parseRuleId t of
              Nothing -> Left (unwords ["Unknown rule id:", T.unpack t])
              Just r -> Right r
        )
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

-- | The confidence gate a check cleared before it shipped. Not a runtime
-- setting: every finding fails regardless.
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

-- | Where in the standards a rule comes from. The guide files still live in the
-- home-manager store, so this is a citation rather than a resolvable path; the
-- golden test against the guides waits on them moving into this repository.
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
