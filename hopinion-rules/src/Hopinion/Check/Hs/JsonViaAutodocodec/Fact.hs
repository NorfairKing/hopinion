module Hopinion.Check.Hs.JsonViaAutodocodec.Fact
  ( EncodingOrigin (..),
    EncodingInstance (..),
    DerivingSplice (..),
  )
where

import Data.Text (Text)
import Hopinion.Facts.Instance
import Hopinion.Facts.Place

-- | Where the body of an encoding instance comes from, as far as autodocodec
-- is concerned.
data EncodingOrigin
  = -- | Derived via the wrapper autodocodec provides for the class, so the
    -- body is the type's 'HasCodec' instance.
    EncodingOriginCodec
  | EncodingOriginWrittenOut
  | -- | Derived by any other means: Generic defaults, the representation of a
    -- newtype, or another via type.
    EncodingOriginDerivedWithoutCodec

-- | An instance of a class that autodocodec can provide, and where its body
-- comes from.
data EncodingInstance = EncodingInstance
  { encodingInstanceFact :: !InstanceFact,
    encodingInstanceOrigin :: !EncodingOrigin
  }

-- | A use of a Template Haskell function that writes JSON instances, by its
-- name without the qualifier.
--
-- By name, because a module rule only has the parse tree, and a function of
-- the project's own that shares a name with one of aeson's is rare enough to
-- suppress where it happens.
data DerivingSplice = DerivingSplice
  { derivingSpliceFunction :: !Text,
    derivingSpliceSpan :: !Span,
    derivingSpliceScope :: !ScopeKey
  }
