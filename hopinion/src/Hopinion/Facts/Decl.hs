{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a module declares, as far as anything that is not a type checker can
-- tell: a name, a kind and a span.
--
-- Its own module, beside 'Hopinion.Facts.Name' and 'Hopinion.Facts.Place' and
-- re-exported with them, because comment attachment needs it and comments are
-- where the fact types that have an owner now live. A leaf keeps that from
-- being a cycle.
module Hopinion.Facts.Decl
  ( DeclKind (..),
    DeclFact (..),
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Facts.Name
import Hopinion.Facts.Place

data DeclKind
  = DeclValue
  | DeclSignature
  | DeclData
  | DeclNewtype
  | DeclTypeSynonym
  | DeclClass
  | DeclInstance
  | DeclPattern
  | DeclForeign
  | DeclOther
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec DeclKind)

instance Validity DeclKind

instance HasCodec DeclKind where
  codec =
    named "DeclKind" $
      stringConstCodec
        ( (DeclValue, "value")
            :| [ (DeclSignature, "signature"),
                 (DeclData, "data"),
                 (DeclNewtype, "newtype"),
                 (DeclTypeSynonym, "type-synonym"),
                 (DeclClass, "class"),
                 (DeclInstance, "instance"),
                 (DeclPattern, "pattern"),
                 (DeclForeign, "foreign"),
                 (DeclOther, "other")
               ]
        )

data DeclFact = DeclFact
  { declFactName :: !DeclName,
    declFactKind :: !DeclKind,
    declFactSpan :: !Span
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec DeclFact)

instance Validity DeclFact

instance HasCodec DeclFact where
  codec =
    object "DeclFact" $
      DeclFact
        <$> requiredField "name" "the declaration's name" .= declFactName
        <*> requiredField "kind" "what sort of declaration it is" .= declFactKind
        <*> requiredField "span" "where it is" .= declFactSpan
