module Thing where

import Foreign.C.Types (CDouble, CInt)

newtype Count = Count Int
  deriving (Show, Eq)

instance Num Count where
  Count a + Count b = Count (a + b)
  Count a * Count b = Count (a * b)
  abs (Count a) = Count (abs a)
  signum (Count a) = Count (signum a)
  fromInteger = Count . fromInteger
  negate (Count a) = Count (negate a)

polymorphic :: (Integral a) => a -> Int
polymorphic = fromIntegral

own :: [Int] -> [Count]
own = map fromIntegral

foreign' :: [CInt] -> [Int]
foreign' = map fromIntegral

floating :: [CDouble] -> [Double]
floating = map realToFrac
