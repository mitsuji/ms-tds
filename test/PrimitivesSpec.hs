{-# LANGUAGE ScopedTypeVariables #-}
module PrimitivesSpec (spec) where

import Test.Hspec
import Test.QuickCheck

import Data.Fixed (Fixed(..))
import Data.Int (Int32, Int64)
import Data.Time (UTCTime(..), fromGregorian, secondsToDiffTime)
import qualified Data.UUID.Types as UUID

import Database.Tds.Message
import Database.Tds.Primitives.Fixed

roundTrip :: (Data a) => TypeInfo -> a -> a
roundTrip ti x = fromRawBytes ti (toRawBytes ti x)

spec :: Spec
spec = do
  describe "Money" $ do
    it "round-trips money (8 byte) including values whose low word has the top bit set" $
      property $ \(i :: Int64) ->
        let Money (MkFixed r) = roundTrip TIMoney8 (Money (MkFixed (fromIntegral i)))
        in r `shouldBe` fromIntegral i
    it "decodes 214748.3648 (low word 0x80000000) as positive" $ do
      let m = Money (MkFixed (2^(31::Int)))
          Money (MkFixed r) = roundTrip TIMoney8 m
      r `shouldBe` 2^(31::Int)
    it "round-trips smallmoney (4 byte)" $
      property $ \(i :: Int32) ->
        let Money (MkFixed r) = roundTrip TIMoney4 (Money (MkFixed (fromIntegral i)))
        in r `shouldBe` fromIntegral i

  describe "Integral" $ do
    it "round-trips bigint" $ property $ \(i :: Int64) ->
      (roundTrip TIInt8 (fromIntegral i :: Integer)) `shouldBe` fromIntegral i
    it "round-trips int" $ property $ \(i :: Int32) ->
      (roundTrip TIInt4 (fromIntegral i :: Int)) `shouldBe` fromIntegral i
    it "round-trips nullable int" $ property $ \(m :: Maybe Int32) ->
      (roundTrip TIIntN4 (fromIntegral <$> m :: Maybe Int)) `shouldBe` (fromIntegral <$> m)

  describe "Float" $ do
    it "round-trips double" $ property $ \(d :: Double) ->
      roundTrip TIFlt8 d `shouldBe` d
    it "round-trips real" $ property $ \(f :: Float) ->
      roundTrip TIFlt4 f `shouldBe` f

  describe "Decimal" $ do
    it "round-trips decimal(18,2)" $ property $ \(i :: Int64) ->
      let x = MkFixed (fromIntegral i `mod` 10^(18::Int)) :: Fixed2
      in roundTrip (TIDecimalN 18 2) x `shouldBe` x
    it "round-trips negative decimal(38,10)" $ property $ \(i :: Integer) ->
      let x = MkFixed (negate (abs i `mod` 10^(38::Int))) :: Fixed10
      in roundTrip (TIDecimalN 38 10) x `shouldBe` x

  describe "DateTime" $ do
    it "round-trips datetime at 1/300 second resolution" $ do
      let t = UTCTime (fromGregorian 2024 2 29) (secondsToDiffTime 45296 + 0.5)
      roundTrip TIDateTime8 t `shouldBe` t
    it "round-trips smalldatetime at minute resolution" $ do
      let t = UTCTime (fromGregorian 2079 6 6) (secondsToDiffTime (23*3600 + 59*60))
      roundTrip TIDateTime4 t `shouldBe` t

  describe "UUID" $
    it "round-trips uniqueidentifier" $ do
      let Just u = UUID.fromString "6f9619ff-8b86-d011-b42d-00c04fc964ff"
      roundTrip TIGUID u `shouldBe` u
