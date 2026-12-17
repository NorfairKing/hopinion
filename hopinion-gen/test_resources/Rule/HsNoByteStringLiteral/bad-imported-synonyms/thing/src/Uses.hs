{-# LANGUAGE OverloadedStrings #-}

module Uses where

import Types (HeaderName, Method)

method :: Method
method = "GET"

header :: HeaderName
header = "Content-Type"
