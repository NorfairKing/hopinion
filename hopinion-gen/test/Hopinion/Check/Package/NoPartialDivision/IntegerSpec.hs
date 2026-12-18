{-# LANGUAGE TypeApplications #-}

module Hopinion.Check.Package.NoPartialDivision.IntegerSpec (spec) where

import Data.Int (Int16, Int32, Int64, Int8)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word16, Word32, Word64, Word8)
import Hopinion.Check.Package.NoPartialDivision.Integer
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec =
  describe "valuesAt" $ do
    it "is the Int8 an integer is congruent to" $
      forAllValid @Int8 $ \a -> forAllValid $ \k ->
        fmap (`valuesAt` (toInteger a + k * 256)) (integerKindOf "Int8") `shouldBe` Just (toInteger a :| [])
    it "is the Int16 an integer is congruent to" $
      forAllValid @Int16 $ \a -> forAllValid $ \k ->
        fmap (`valuesAt` (toInteger a + k * 65536)) (integerKindOf "Int16") `shouldBe` Just (toInteger a :| [])
    it "is the Int32 an integer is congruent to" $
      forAllValid @Int32 $ \a -> forAllValid $ \k ->
        fmap (`valuesAt` (toInteger a + k * 4294967296)) (integerKindOf "Int32") `shouldBe` Just (toInteger a :| [])
    it "is the Int64 an integer is congruent to" $
      forAllValid @Int64 $ \a -> forAllValid $ \k ->
        fmap (`valuesAt` (toInteger a + k * 18446744073709551616)) (integerKindOf "Int64") `shouldBe` Just (toInteger a :| [])
    it "is the Word8 an integer is congruent to" $
      forAllValid @Word8 $ \a -> forAllValid $ \k ->
        fmap (`valuesAt` (toInteger a + k * 256)) (integerKindOf "Word8") `shouldBe` Just (toInteger a :| [])
    it "is the Word16 an integer is congruent to" $
      forAllValid @Word16 $ \a -> forAllValid $ \k ->
        fmap (`valuesAt` (toInteger a + k * 65536)) (integerKindOf "Word16") `shouldBe` Just (toInteger a :| [])
    it "is the Word32 an integer is congruent to" $
      forAllValid @Word32 $ \a -> forAllValid $ \k ->
        fmap (`valuesAt` (toInteger a + k * 4294967296)) (integerKindOf "Word32") `shouldBe` Just (toInteger a :| [])
    it "is the Word64 an integer is congruent to" $
      forAllValid @Word64 $ \a -> forAllValid $ \k ->
        fmap (`valuesAt` (toInteger a + k * 18446744073709551616)) (integerKindOf "Word64") `shouldBe` Just (toInteger a :| [])
    it "is the product Int8 multiplies its factors to" $
      forAllValid @Int8 $ \a -> forAllValid $ \b ->
        fmap (`valuesAt` (toInteger a * toInteger b)) (integerKindOf "Int8") `shouldBe` Just (toInteger (a * b) :| [])
    it "is the product Word32 multiplies its factors to" $
      forAllValid @Word32 $ \a -> forAllValid $ \b ->
        fmap (`valuesAt` (toInteger a * toInteger b)) (integerKindOf "Word32") `shouldBe` Just (toInteger (a * b) :| [])
    it "is the product of two Int32s at Int of 32 and of 64 bits" $
      forAllValid @Int32 $ \a -> forAllValid $ \b ->
        fmap (`valuesAt` (toInteger a * toInteger b)) (integerKindOf "Int")
          `shouldBe` Just (toInteger (a * b) :| [toInteger a * toInteger b])
    it "is the product of two Word32s at Word of 32 and of 64 bits" $
      forAllValid @Word32 $ \a -> forAllValid $ \b ->
        fmap (`valuesAt` (toInteger a * toInteger b)) (integerKindOf "Word")
          `shouldBe` Just (toInteger (a * b) :| [toInteger a * toInteger b])
    it "is the exact value at Integer" $
      forAllValid $ \n ->
        fmap (`valuesAt` n) (integerKindOf "Integer") `shouldBe` Just (n :| [])
    it "is the exact value at Natural" $
      forAllValid $ \n ->
        fmap (`valuesAt` n) (integerKindOf "Natural") `shouldBe` Just (n :| [])
    it "is 0 for 65536 * 65536 at Word32" $
      fmap (`valuesAt` (65536 * 65536)) (integerKindOf "Word32") `shouldBe` Just (0 :| [])
    it "is -1 for 17 * 15 at Int8" $
      fmap (`valuesAt` (17 * 15)) (integerKindOf "Int8") `shouldBe` Just ((-1) :| [])
