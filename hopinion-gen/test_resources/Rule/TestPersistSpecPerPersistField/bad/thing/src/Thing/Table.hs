{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- persistent declares the record and its Key, and writes a PersistField
-- instance for both. Neither type is one this package wrote, so neither
-- instance is this package's to test.
module Thing.Table where

import Data.Text (Text)
import Database.Persist.TH

share
  [mkPersist sqlSettings]
  [persistLowerCase|
Row
    name Text
|]
