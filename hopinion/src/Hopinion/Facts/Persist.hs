-- | Reading a fact back out of a column it was stored in whole.
--
-- A fact with a shape rather than a spelling goes to the database through the
-- codec it already carries, so nothing queries into it and there is one
-- encoding of it rather than two. This is the other half of that trip, and it
-- is here rather than beside either caller because both the plain facts and the
-- suppression ones need it and neither can import the other.
--
-- The one place in the tool where a failure is a 'Text' rather than a type of
-- its own: it is @persistent@'s 'PersistField', whose 'fromPersistValue' this
-- has to be a valid implementation of, so the shape is the library's rather than
-- a choice made here.
module Hopinion.Facts.Persist (fromPersistValueViaCodec) where

import Autodocodec
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LB
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.Persist

fromPersistValueViaCodec :: (HasCodec a) => PersistValue -> Either Text a
fromPersistValueViaCodec v = do
  t <- fromPersistValue v
  case JSON.eitherDecode (LB.fromStrict (TE.encodeUtf8 t)) of
    Left err -> Left (T.pack err)
    Right value -> first T.pack (JSON.parseEither parseJSONViaCodec value)
