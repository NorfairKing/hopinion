{-# LANGUAGE StrictData #-}

module GoodStrictData where

data Point = Point
  { pointX :: Int,
    pointY :: Int
  }

data Stream = Stream Int ~Stream -- Lazy, so that a stream can be infinite.
