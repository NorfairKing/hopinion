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

-- persistent declares the record and its Key, and writes ToJSON and FromJSON
-- for the Key. The Key is not a type this package wrote, so those instances
-- are not this package's to test.
module Thing.Table where

import Data.Text (Text)
import Database.Persist.TH

share
  [mkPersist sqlSettings]
  [persistLowerCase|
Row
    name Text
|]
