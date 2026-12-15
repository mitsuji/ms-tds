{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | 'fromRawBytesEither': the same values as 'fromRawBytes', and the reason
-- instead of an exception when a value is not convertible.
module ConvertSpec (spec) where

import Test.Hspec
import Test.QuickCheck hiding (Fixed)

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as B
import Data.Either (isLeft)
import Data.Fixed (Fixed, E2)
import Data.Int (Int16, Int32, Int64)
import Data.List (isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (Day(..), LocalTime(..), TimeOfDay(..), fromGregorian)
import qualified Data.UUID.Types as UUID
import Data.Word (Word8, byteSwap32)

import Database.Tds.Message

import DataStreamSpec (col)


-- | 'fromRawBytesEither', failing the test when it throws instead of
-- returning 'Left' (the reason is evaluated too).
eitherOf :: Data a => TypeInfo -> RawBytes -> IO (Either String a)
eitherOf ti rb = do
  r <- try (evaluate (fromRawBytesEither ti rb))
  case r of
    Left (e :: SomeException) -> error ("fromRawBytesEither threw: " <> show e)
    Right (Left m) -> length m `seq` return (Left m)
    Right x -> return x

-- | 'fromRawBytesEither' gives what 'fromRawBytes' gives.
agrees :: forall a. (Data a, Eq a, Show a) => TypeInfo -> RawBytes -> a -> Expectation
agrees ti rb _ = eitherOf ti rb `shouldReturn` Right (fromRawBytes ti rb :: a)

-- | 'fromRawBytesEither' returns 'Left' with a reason containing the text.
leftWith :: forall a. (Data a, Show a) => a -> TypeInfo -> RawBytes -> String -> Expectation
leftWith _ ti rb part = do
  r <- eitherOf ti rb :: IO (Either String a)
  case r of
    Left m -> m `shouldSatisfy` (part `isInfixOf`)
    Right x -> expectationFailure ("not Left: " <> show x)

isLeftOf :: forall a. (Data a, Show a) => a -> TypeInfo -> RawBytes -> Expectation
isLeftOf _ ti rb = (eitherOf ti rb :: IO (Either String a)) >>= (`shouldSatisfy` isLeft)

int :: Int
int = 0

double :: Double
double = 0

text :: T.Text
text = ""

bytes :: B.ByteString
bytes = ""

day :: Day
day = ModifiedJulianDay 0

genDay :: Gen Day
genDay = ModifiedJulianDay <$> choose (toModifiedJulianDay (fromGregorian 1 1 1), toModifiedJulianDay (fromGregorian 9999 12 31))

utf16 :: [Word8] -> RawBytes
utf16 = Just . B.pack


spec :: Spec
spec = do
  describe "the same values as fromRawBytes" $ do
    it "bigint" $
      property $ \(i :: Int64) -> mapM_ (\ti -> eitherOf ti (toRawBytes ti (fromIntegral i :: Int)) `shouldReturn` Right (fromIntegral i :: Int)) [TIInt8, TIIntN8]
    it "int" $
      property $ \(i :: Int32) -> mapM_ (\ti -> eitherOf ti (toRawBytes ti (fromIntegral i :: Int)) `shouldReturn` Right (fromIntegral i :: Integer)) [TIInt4, TIIntN4]
    it "smallint" $
      property $ \(i :: Int16) -> mapM_ (\ti -> eitherOf ti (toRawBytes ti (fromIntegral i :: Int)) `shouldReturn` Right (fromIntegral i :: Int)) [TIInt2, TIIntN2]
    it "tinyint" $
      property $ \(w :: Word8) -> mapM_ (\ti -> eitherOf ti (toRawBytes ti (fromIntegral w :: Int)) `shouldReturn` Right (fromIntegral w :: Int)) [TIInt1, TIIntN1]
    it "an integer of a wider type (Int of bigint, Integer of tinyint)" $ do
      eitherOf TIIntN8 (toRawBytes TIIntN8 (-5 :: Int)) `shouldReturn` Right (-5 :: Integer)
      eitherOf TIInt1 (Just (B.pack [0xff])) `shouldReturn` Right (255 :: Int)
    it "bit as Bool" $
      property $ \(b :: Bool) -> mapM_ (\ti -> eitherOf ti (toRawBytes ti b) `shouldReturn` Right b) [TIBit, TIBitN]
    it "any integer as Bool" $
      eitherOf TIIntN4 (Just (B.pack [2, 0, 0, 0])) `shouldReturn` Right True
    it "float" $
      property $ \(d :: Double) -> mapM_ (\ti -> eitherOf ti (toRawBytes ti d) `shouldReturn` Right d) [TIFlt8, TIFltN8]
    it "real" $
      property $ \(f :: Float) -> mapM_ (\ti -> eitherOf ti (toRawBytes ti f) `shouldReturn` Right f) [TIFlt4, TIFltN4]
    it "real as Double" $
      property $ \(f :: Float) -> agrees TIFltN4 (toRawBytes TIFltN4 f) double
    it "nvarchar, nchar and ntext" $
      property $ \(s :: String) -> let t = T.pack s in
        mapM_ (\ti -> eitherOf ti (toRawBytes ti t) `shouldReturn` Right t) [TINVarChar 0xffff col, TINChar 4000 col, TINText 0x7ffffffe col]
    it "surrogate pairs and an empty string" $ do
      eitherOf (TINVarChar 10 col) (Just (T.encodeUtf16LE "a\x1F600z")) `shouldReturn` Right ("a\x1F600z" :: T.Text)
      eitherOf (TINVarChar 10 col) (Just "") `shouldReturn` Right ("" :: T.Text)
    it "varchar in the code page of its collation" $ do
      let japanese = Collation (byteSwap32 0x00d00411) 0
      eitherOf (TIBigVarChar 10 japanese) (Just (B.pack [0x82, 0xa0, 0x93, 0xfa])) `shouldReturn` Right ("あ日" :: T.Text)
    it "binary and varchar as ByteString" $ do
      property $ \(ws :: [Word8]) -> mapM_ (\ti -> eitherOf ti (Just (B.pack ws)) `shouldReturn` Right (B.pack ws))
        [TIBigVarBinary 0xffff, TIBigBinary 8000, TIBigVarChar 8000 col, TIBigChar 8000 col, TIImage 0x7fffffff]
    it "date" $
      forAll genDay $ \d -> eitherOf TIDate (toRawBytes TIDate d) `shouldReturn` Right d
    it "the types without a conversion of their own (through fromRawBytes)" $ do
      let lt = LocalTime (fromGregorian 2024 2 29) (TimeOfDay 12 34 56.1234567)
      eitherOf (TIDateTime2 7) (toRawBytes (TIDateTime2 7) lt) `shouldReturn` Right lt
      eitherOf (TIDecimalN 18 2) (toRawBytes (TIDecimalN 18 2) (12.34 :: Fixed E2)) `shouldReturn` Right (12.34 :: Fixed E2)
      let Just u = UUID.fromString "00112233-4455-6677-8899-aabbccddeeff"
      eitherOf TIGUID (toRawBytes TIGUID u) `shouldReturn` Right u
      eitherOf TIIntN4 Nothing `shouldReturn` Right (Nothing :: Maybe Int)
      eitherOf TIIntN4 (toRawBytes TIIntN4 (Just (7 :: Int))) `shouldReturn` Right (Just (7 :: Int))

  describe "the reason instead of an exception" $ do
    it "for NULL of a type that is not Maybe" $ do
      leftWith int TIIntN4 Nothing "Null"
      leftWith (0 :: Integer) TIIntN8 Nothing "Null"
      leftWith False TIBitN Nothing "Null"
      leftWith double TIFltN8 Nothing "Null"
      leftWith (0 :: Float) TIFltN4 Nothing "Null"
      leftWith text (TINVarChar 10 col) Nothing "Null"
      leftWith bytes (TIBigVarBinary 10) Nothing "Null"
      leftWith day TIDate Nothing "Null"
      isLeftOf (LocalTime day (TimeOfDay 0 0 0)) (TIDateTime2 7) Nothing
    it "for a type that does not match" $ do
      leftWith int TIFlt8 (Just (B.replicate 8 0)) "not convertible"
      leftWith int (TINVarChar 10 col) (Just "1\0") "not convertible"
      leftWith double TIInt4 (Just (B.replicate 4 0)) "not convertible"
      leftWith text TIInt4 (Just (B.replicate 4 0)) "not convertible"
      leftWith bytes TIInt4 (Just (B.replicate 4 0)) "not convertible"
      leftWith day TIIntN4 (Just (B.replicate 4 0)) "not convertible"
      leftWith False (TINVarChar 10 col) (Just "1\0") "not convertible"
    it "for a value of a wrong length" $ do
      isLeftOf int TIIntN4 (Just (B.pack [1, 2, 3]))
      isLeftOf int TIInt2 (Just (B.pack [1]))
      isLeftOf double TIFlt8 (Just (B.replicate 4 0))
      isLeftOf day TIDate (Just (B.pack [1, 2]))
    it "for UTF-16 that is not valid" $ do
      leftWith text (TINVarChar 10 col) (utf16 [0x61]) "UTF-16"                        -- odd length
      leftWith text (TINVarChar 10 col) (utf16 [0x3d, 0xd8]) "UTF-16"                  -- high surrogate at the end
      leftWith text (TINVarChar 10 col) (utf16 [0x3d, 0xd8, 0x61, 0x00]) "UTF-16"      -- high surrogate and 'a'
      leftWith text (TINChar 10 col) (utf16 [0x00, 0xdc, 0x61, 0x00]) "UTF-16"         -- low surrogate first
      leftWith text (TINText 10 col) (utf16 [0x3d, 0xd8, 0x3d, 0xd8, 0x00, 0xde]) "UTF-16"
