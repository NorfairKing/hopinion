{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Hs.PrefixNaming.Fact
  ( NameRole (..),
    UnprefixedName (..),
    nameIsRight,
    newtypeFieldName,
    suggestedName,
    fieldPrefix,
  )
where

import Data.Char (isLower, isUpper, toLower, toUpper)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Facts.Name
import Hopinion.Facts.Place

-- | Which of the names a data declaration introduces this is.
--
-- Three rather than one because what each is held to differs: a constructor
-- takes the type's name as it is written, a field takes it with the first
-- letter lowered, and the one field of a newtype takes a single spelling of
-- its own.
data NameRole
  = NameRoleConstructor
  | NameRoleField
  | NameRoleNewtypeField

-- | One constructor or field whose name is not what its role asks for.
--
-- The span is the name alone, because the name alone is what changes: the rest
-- of the declaration is the same before and after.
data UnprefixedName = UnprefixedName
  { unprefixedNameRole :: !NameRole,
    unprefixedNameWritten :: !Text,
    unprefixedNameType :: !TypeHead,
    unprefixedNameSpan :: !Span,
    unprefixedNameScope :: !ScopeKey
  }

-- | Whether a name of this role, belonging to this type, is what it should be.
nameIsRight :: NameRole -> TypeHead -> Text -> Bool
nameIsRight = \case
  NameRoleConstructor -> prefixedByType
  NameRoleField -> prefixedByType
  NameRoleNewtypeField -> \th written -> written == newtypeFieldName th

-- | Whether this name starts with the name of the type it belongs to.
--
-- Case is ignored, which is what lets one predicate answer for a constructor
-- and for a field. A field lowers the first letter of the type's name, and a
-- type whose name opens with an acronym has more than the first letter lowered
-- by anyone writing the field by hand, so the case of the prefix is not
-- something to hold a name to. What is held to is that the whole of the name is
-- there: an abbreviation of it is what this rule exists to refuse.
prefixedByType :: TypeHead -> Text -> Bool
prefixedByType th written = T.isPrefixOf (T.toLower (unTypeHead th)) (T.toLower written)

-- | What the one field of a newtype is called.
--
-- A prefix on a field says which type it belongs to, which is worth saying
-- because the fields of a data type have to be told apart from one another. A
-- newtype has exactly one field and so has nothing to tell it apart from, and
-- the prefix would only repeat what the declaration already says. The name
-- says the useful thing instead, that applying it undoes the wrapper, and it
-- says it in the one spelling the whole ecosystem already uses, so this is
-- held to exactly rather than to a prefix.
newtypeFieldName :: TypeHead -> Text
newtypeFieldName th = T.concat ["un", unTypeHead th]

-- | A name this role may have, close to the one written: the type's prefix in
-- front of what was written.
--
-- What was written may already open with an abbreviation of the type's name,
-- such as @conf@ in @confPath@ for a @Configuration@, and then the prefix
-- takes the abbreviation's place rather than standing in front of it.
-- That is read off a word boundary, so @cfgPath@ keeps its @cfg@.
suggestedName :: NameRole -> TypeHead -> Text -> Text
suggestedName role th writtenText =
  let typeName :: String
      typeName = T.unpack (unTypeHead th)
      written :: String
      written = T.unpack writtenText
      abbreviated :: Int
      abbreviated = length (takeWhile id (zipWith (==) (map toLower written) (map toLower typeName)))
      rest :: String
      rest = case drop abbreviated written of
        afterAbbreviation@(c : _) | abbreviated > 0, isUpper c -> afterAbbreviation
        _ -> written
   in case role of
        NameRoleConstructor -> T.pack (concat [typeName, capitalised rest])
        NameRoleField -> T.pack (concat [fieldPrefix typeName, capitalised rest])
        NameRoleNewtypeField -> newtypeFieldName th

-- | The prefix a field of a type of this name takes: the name with its first
-- word lowered, so that @URL@ gives @url@ and @HTTPRequest@ gives
-- @httpRequest@.
fieldPrefix :: String -> String
fieldPrefix typeName =
  let (upper, rest) = span isUpper typeName
   in case (reverse upper, rest) of
        (lastUpper : earlier@(_ : _), next : _)
          | isLower next -> concat [map toLower (reverse earlier), [lastUpper], rest]
        _ -> concat [map toLower upper, rest]

capitalised :: String -> String
capitalised = \case
  c : rest -> toUpper c : rest
  [] -> []
