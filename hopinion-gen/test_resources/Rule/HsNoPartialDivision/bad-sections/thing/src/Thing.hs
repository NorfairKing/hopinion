module Thing where

import Control.Monad (foldM)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Ratio ((%))

rates :: Rational -> Map String Rational -> Map String Rational
rates eurToChf m =
  Map.insert "EUR" (1 / eurToChf) $
    Map.map (/ eurToChf) m

perRate :: Rational -> [Rational] -> [Rational]
perRate r = map (/ r)

divided :: Int -> [Int] -> [Int]
divided d = map (`div` d)

ratios :: Integer -> [Integer] -> [Rational]
ratios d = map (% d)

powers :: Int -> [Int] -> [Int]
powers e = map (^ e)

leftSection :: Int -> [Int] -> [Int]
leftSection n = map (n `div`)

ratesFrom :: [(String, Rational)] -> Either String (Map String Rational)
ratesFrom pairs = do
  eurRates <-
    foldM
      ( \rates (currency, rate) ->
          if Map.member currency rates
            then Left currency
            else Right (Map.insert currency rate rates)
      )
      Map.empty
      pairs
  eurToChf <- maybe (Left "CHF") Right $ Map.lookup "CHF" eurRates
  pure $
    Map.insert "EUR" (1 / eurToChf) $
      Map.map (/ eurToChf) $
        Map.delete "CHF" eurRates
