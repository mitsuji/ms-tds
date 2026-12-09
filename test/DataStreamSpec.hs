{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | TYPE_INFO, the encoding of values (RawBytes) and the conversions between
-- RawBytes and Haskell types ('Data') for every TDS 7.1 data type.
module DataStreamSpec (spec, col, typeInfos, rawBytesFor, encodeRaw) where

import Test.Hspec
import Test.QuickCheck

import Control.Exception (evaluate, ErrorCall)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Binary (encode, decode, get)
import Data.Binary.Get (runGetOrFail)
import Data.Binary.Put (runPut)
import Data.Binary.Get (runGet)
import Data.Fixed (Fixed(..))
import Data.Int (Int16, Int32, Int64)
import Data.Word (Word8, byteSwap32)
import Control.Monad (forM_)
import Data.Time (UTCTime(..), fromGregorian, secondsToDiffTime, picosecondsToDiffTime)
import qualified Data.UUID.Types as UUID

import Database.Tds.Message
import Database.Tds.Message.DataStream (getRawBytes, putRawBytes)
import Database.Tds.Primitives.Fixed


col :: Collation
col = Collation 0x0904d000 0x34

-- | Every TYPE_INFO of TDS 7.1 with its encoding.
typeInfos :: [(TypeInfo, [Word8])]
typeInfos =
  [ (TINull, [0x1f]), (TIBit, [0x32]), (TIInt1, [0x30]), (TIInt2, [0x34]), (TIInt4, [0x38])
  , (TIInt8, [0x7f]), (TIMoney4, [0x7a]), (TIMoney8, [0x3c]), (TIDateTime4, [0x3a])
  , (TIDateTime8, [0x3d]), (TIFlt4, [0x3b]), (TIFlt8, [0x3e])
  , (TIBitN, [0x68, 1]), (TIIntN1, [0x26, 1]), (TIIntN2, [0x26, 2]), (TIIntN4, [0x26, 4])
  , (TIIntN8, [0x26, 8]), (TIMoneyN4, [0x6e, 4]), (TIMoneyN8, [0x6e, 8])
  , (TIDateTimeN4, [0x6f, 4]), (TIDateTimeN8, [0x6f, 8]), (TIFltN4, [0x6d, 4]), (TIFltN8, [0x6d, 8])
  , (TIGUID, [0x24, 16])
  , (TIDecimalN 18 2, [0x6a, 9, 18, 2]), (TINumericN 38 10, [0x6c, 17, 38, 10])
  , (TIChar 10, [0x2f, 10]), (TIVarChar 20, [0x27, 20])
  , (TIBigChar 10 col, [0xaf, 10, 0] <> colBytes), (TIBigVarChar 8000 col, [0xa7, 0x40, 0x1f] <> colBytes)
  , (TIText 0x7fffffff col, [0x23, 0xff, 0xff, 0xff, 0x7f] <> colBytes)
  , (TINChar 20 col, [0xef, 20, 0] <> colBytes), (TINVarChar 8000 col, [0xe7, 0x40, 0x1f] <> colBytes)
  , (TINText 0x7ffffffe col, [0x63, 0xfe, 0xff, 0xff, 0x7f] <> colBytes)
  , (TIBinary 10, [0x2d, 10]), (TIVarBinary 20, [0x25, 20])
  , (TIBigBinary 10, [0xad, 10, 0]), (TIBigVarBinary 8000, [0xa5, 0x40, 0x1f])
  , (TIImage 0x7fffffff, [0x22, 0xff, 0xff, 0xff, 0x7f])
  ]
  where colBytes = [0x09, 0x04, 0xd0, 0x00, 0x34]

decodeTypeInfo :: LB.ByteString -> Either String TypeInfo
decodeTypeInfo bs = case runGetOrFail get bs of
  Left (_, _, e) -> Left e
  Right (rest, _, x) | LB.null rest -> Right x
                     | otherwise -> Left ("trailing bytes: " <> show rest)

-- | The NULL marker of a type (Nothing: the type has no NULL).
nullMarker :: TypeInfo -> Maybe [Word8]
nullMarker ti = case ti of
  TINull -> Just []
  TIBit -> Nothing; TIInt1 -> Nothing; TIInt2 -> Nothing; TIInt4 -> Nothing; TIInt8 -> Nothing
  TIMoney4 -> Nothing; TIMoney8 -> Nothing; TIDateTime4 -> Nothing; TIDateTime8 -> Nothing
  TIFlt4 -> Nothing; TIFlt8 -> Nothing
  TIChar _ -> Just [0xff]; TIVarChar _ -> Just [0xff]; TIBinary _ -> Just [0xff]; TIVarBinary _ -> Just [0xff]
  TIBigChar _ _ -> Just [0xff, 0xff]; TIBigVarChar _ _ -> Just [0xff, 0xff]
  TINChar _ _ -> Just [0xff, 0xff]; TINVarChar _ _ -> Just [0xff, 0xff]
  TIBigBinary _ -> Just [0xff, 0xff]; TIBigVarBinary _ -> Just [0xff, 0xff]
  TIText _ _ -> Just [0xff, 0xff, 0xff, 0xff]; TINText _ _ -> Just [0xff, 0xff, 0xff, 0xff]
  TIImage _ -> Just [0xff, 0xff, 0xff, 0xff]
  _ -> Just [0x00] -- the N types, GUID, decimal / numeric

-- | The length of the value of a fixed length type.
fixedLength :: TypeInfo -> Maybe Int
fixedLength ti = case ti of
  TIBit -> Just 1; TIInt1 -> Just 1; TIInt2 -> Just 2; TIInt4 -> Just 4; TIInt8 -> Just 8
  TIMoney4 -> Just 4; TIMoney8 -> Just 8; TIDateTime4 -> Just 4; TIDateTime8 -> Just 8
  TIFlt4 -> Just 4; TIFlt8 -> Just 8
  TIBitN -> Just 1; TIIntN1 -> Just 1; TIIntN2 -> Just 2; TIIntN4 -> Just 4; TIIntN8 -> Just 8
  TIMoneyN4 -> Just 4; TIMoneyN8 -> Just 8; TIDateTimeN4 -> Just 4; TIDateTimeN8 -> Just 8
  TIFltN4 -> Just 4; TIFltN8 -> Just 8; TIGUID -> Just 16
  TIDecimalN _ _ -> Just 9; TINumericN _ _ -> Just 17
  _ -> Nothing

-- | The longest value of a variable length type in this test.
maxLength :: TypeInfo -> Int
maxLength ti = case ti of
  TIChar _ -> 254; TIVarChar _ -> 254; TIBinary _ -> 254; TIVarBinary _ -> 254
  TIText _ _ -> 10000; TINText _ _ -> 10000; TIImage _ -> 10000
  _ -> 8000

rawBytesFor :: TypeInfo -> Gen RawBytes
rawBytesFor TINull = return Nothing
rawBytesFor ti = do
  let bytes n = LB.pack <$> vectorOf n arbitrary
  value <- case fixedLength ti of
    Just n -> bytes n
    Nothing -> chooseInt (0, maxLength ti) >>= bytes
  case nullMarker ti of
    Nothing -> return (Just value)
    Just _ -> frequency [(1, return Nothing), (4, return (Just value))]

encodeRaw :: TypeInfo -> RawBytes -> LB.ByteString
encodeRaw ti rb = runPut (putRawBytes ti rb)

roundTrip :: Data a => TypeInfo -> a -> a
roundTrip ti x = fromRawBytes ti (toRawBytes ti x)

shouldFail :: a -> Expectation
shouldFail x = evaluate x `shouldThrow` (\(_ :: ErrorCall) -> True)

utc :: Integer -> Int -> Int -> Integer -> UTCTime
utc y m d s = UTCTime (fromGregorian y m d) (secondsToDiffTime s)

uuid :: UUID.UUID
Just uuid = UUID.fromString "00112233-4455-6677-8899-aabbccddeeff"


spec :: Spec
spec = do
  describe "TYPE_INFO" $ do
    it "encodes every type as in [MS-TDS] 2.2.5.4" $
      mapM_ (\(ti, bs) -> (show ti, LB.unpack (encode ti)) `shouldBe` (show ti, bs)) typeInfos
    it "decodes what it encodes" $
      mapM_ (\(ti, bs) -> fmap show (decodeTypeInfo (LB.pack bs)) `shouldBe` Right (show ti)) typeInfos
    it "reads the legacy decimal (0x37) and numeric (0x3f) types" $ do
      fmap show (decodeTypeInfo (LB.pack [0x37, 5, 9, 2])) `shouldBe` Right (show (TIDecimalN 9 2))
      fmap show (decodeTypeInfo (LB.pack [0x3f, 5, 9, 2])) `shouldBe` Right (show (TINumericN 9 2))
    it "declares the length of decimal / numeric from the precision" $
      mapM_ (\(p, len) -> LB.unpack (encode (TIDecimalN p 0)) `shouldBe` [0x6a, len + 1, p, 0])
        [(1, 4), (9, 4), (10, 8), (19, 8), (20, 12), (28, 12), (29, 16), (38, 16)]
    it "rejects an invalid length of a nullable fixed length type" $
      mapM_ (\bs -> decodeTypeInfo (LB.pack bs) `shouldSatisfy` either (const True) (const False))
        [[0x26, 3], [0x6e, 2], [0x6f, 2], [0x6d, 2], [0x24, 8]]
    it "rejects an unknown type" $
      decodeTypeInfo (LB.pack [0x01]) `shouldSatisfy` either (const True) (const False)

  describe "RawBytes" $ do
    it "round-trips values of every type" $
      forAll (elements (map fst typeInfos)) $ \ti -> forAll (rawBytesFor ti) $ \rb ->
        runGet (getRawBytes ti) (encodeRaw ti rb) `shouldBe` rb
    it "consumes exactly the encoded value" $
      forAll (elements (map fst typeInfos)) $ \ti -> forAll (rawBytesFor ti) $ \rb ->
        case runGetOrFail (getRawBytes ti) (encodeRaw ti rb <> "rest") of
          Right (rest, _, _) -> rest `shouldBe` "rest"
          Left (_, _, e) -> expectationFailure e
    it "encodes NULL with the marker of the type" $
      mapM_ (\(ti, _) -> case nullMarker ti of
                Just marker -> (show ti, LB.unpack (encodeRaw ti Nothing)) `shouldBe` (show ti, marker)
                Nothing -> shouldFail (LB.length (encodeRaw ti Nothing)))
        typeInfos
    it "prefixes a value with its length (1, 2 or 4 bytes)" $ do
      LB.unpack (encodeRaw TIIntN4 (Just (LB.pack [1, 2, 3, 4]))) `shouldBe` [4, 1, 2, 3, 4]
      LB.unpack (encodeRaw (TIVarChar 10) (Just "ab")) `shouldBe` [2, 0x61, 0x62]
      LB.unpack (encodeRaw (TINVarChar 10 col) (Just "a\0")) `shouldBe` [2, 0, 0x61, 0]
      LB.unpack (encodeRaw (TIText 10 col) (Just "a")) `shouldBe` [1, 0, 0, 0, 0x61]
      LB.unpack (encodeRaw TIInt4 (Just (LB.pack [1, 2, 3, 4]))) `shouldBe` [1, 2, 3, 4]

  describe "Data" $ do
    describe "Null" $ do
      it "converts NULL" $ show (fromRawBytes TINull Nothing :: Null) `shouldBe` "Null"
      it "is sent as nothing" $ toRawBytes TINull Null `shouldBe` Nothing
      it "rejects other types" $ shouldFail (toRawBytes TIInt4 Null)

    describe "Bool" $ do
      it "round-trips bit" $ property $ \(b :: Bool) -> roundTrip TIBit b `shouldBe` b
      it "reads any non-zero value as True" $
        (fromRawBytes TIInt4 (Just (LB.pack [2, 0, 0, 0])) :: Bool) `shouldBe` True
      it "encodes True as 1" $ toRawBytes TIBitN True `shouldBe` Just (LB.pack [1])
      it "round-trips nullable bit" $ property $ \(b :: Maybe Bool) -> roundTrip TIBitN b `shouldBe` b

    describe "Int / Integer" $ do
      it "round-trips tinyint (0 - 255)" $ property $ \(w :: Word8) ->
        roundTrip TIInt1 (fromIntegral w :: Int) `shouldBe` fromIntegral w
      it "round-trips smallint" $ property $ \(i :: Int16) ->
        roundTrip TIInt2 (fromIntegral i :: Int) `shouldBe` fromIntegral i
      it "round-trips int" $ property $ \(i :: Int32) ->
        roundTrip TIIntN4 (fromIntegral i :: Integer) `shouldBe` fromIntegral i
      it "round-trips bigint" $ property $ \(i :: Int64) ->
        roundTrip TIIntN8 (fromIntegral i :: Int) `shouldBe` fromIntegral i
      it "encodes little endian" $ do
        toRawBytes TIInt4 (-2 :: Int) `shouldBe` Just (LB.pack [0xfe, 0xff, 0xff, 0xff])
        toRawBytes TIInt2 (0x1234 :: Int) `shouldBe` Just (LB.pack [0x34, 0x12])
      it "reads every integral type" $
        mapM_ (\ti -> roundTrip ti (100 :: Int) `shouldBe` 100)
          [TIInt1, TIInt2, TIInt4, TIInt8, TIIntN1, TIIntN2, TIIntN4, TIIntN8]
      it "round-trips Nothing as NULL of the nullable types" $
        mapM_ (\ti -> (toRawBytes ti (Nothing :: Maybe Int), fromRawBytes ti Nothing :: Maybe Integer)
                        `shouldBe` (Nothing, Nothing))
          [TIBitN, TIIntN1, TIIntN2, TIIntN4, TIIntN8]
      it "accepts the bounds of every integral type" $ do
        mapM_ (\(ti, lo, hi) -> map (roundTrip ti) [lo, hi] `shouldBe` [lo, hi])
          [ (TIInt1, 0, 255), (TIIntN1, 0, 255), (TIInt2, -32768, 32767), (TIIntN2, -32768, 32767)
          , (TIInt4, -2147483648, 2147483647), (TIIntN4, -2147483648, 2147483647)
          , (TIInt8, -9223372036854775808, 9223372036854775807), (TIIntN8, -9223372036854775808, 9223372036854775807 :: Integer) ]
      it "rejects values out of the range of the type instead of wrapping them" $ do
        mapM_ (\(ti, v) -> shouldFail (maybe 0 LB.length (toRawBytes ti v)))
          [ (TIInt1, 256), (TIInt1, -1), (TIIntN1, 256), (TIInt2, 32768), (TIIntN2, -32769)
          , (TIInt4, 2147483648), (TIIntN4, -2147483649)
          , (TIInt8, 9223372036854775808), (TIIntN8, -9223372036854775809 :: Integer) ]
        shouldFail (maybe 0 LB.length (toRawBytes TIIntN4 (4294967296 :: Int)))
        shouldFail (maybe 0 LB.length (toRawBytes TIIntN4 (Just 4294967296 :: Maybe Int)))
      it "rejects Nothing for a type that is not nullable" $
        shouldFail (toRawBytes TIInt4 (Nothing :: Maybe Int))
      it "rejects NULL for a non-Maybe type" $
        shouldFail (fromRawBytes TIIntN4 Nothing :: Int)
      it "rejects a type that is not integral" $ do
        shouldFail (fromRawBytes TIFlt8 (Just (LB.replicate 8 0)) :: Int)
        shouldFail (toRawBytes (TINVarChar 10 col) (1 :: Int))

    describe "Money" $ do
      let money :: Integer -> Money
          money = Money . MkFixed
          unMoney (Money (MkFixed i)) = i
      it "round-trips money (nullable)" $
        property $ \(i :: Int64) -> unMoney (roundTrip TIMoneyN8 (money (fromIntegral i))) `shouldBe` fromIntegral i
      it "round-trips smallmoney (nullable)" $
        property $ \(i :: Int32) -> unMoney (roundTrip TIMoneyN4 (money (fromIntegral i))) `shouldBe` fromIntegral i
      it "encodes 1.0000 as the high and low 32 bits" $ do
        toRawBytes TIMoney8 (money 10000) `shouldBe` Just (LB.pack [0, 0, 0, 0, 0x10, 0x27, 0, 0])
        toRawBytes TIMoney4 (money 10000) `shouldBe` Just (LB.pack [0x10, 0x27, 0, 0])
      it "converts NULL to Nothing" $ do
        fmap unMoney (fromRawBytes TIMoneyN8 Nothing :: Maybe Money) `shouldBe` Nothing
        toRawBytes TIMoneyN4 (Nothing :: Maybe Money) `shouldBe` Nothing
      it "rejects Nothing for money (not nullable) and other types" $ do
        shouldFail (toRawBytes TIMoney8 (Nothing :: Maybe Money))
        shouldFail (toRawBytes TIInt8 (money 1))

    describe "UTCTime" $ do
      it "encodes datetime as days since 1900-01-01 and 1/300 seconds" $ do
        toRawBytes TIDateTime8 (utc 1900 1 1 0) `shouldBe` Just (LB.replicate 8 0)
        toRawBytes TIDateTime8 (utc 1900 1 2 1) `shouldBe` Just (LB.pack [1, 0, 0, 0, 44, 1, 0, 0])
        toRawBytes TIDateTime8 (utc 1899 12 31 0) `shouldBe` Just (LB.pack [0xff, 0xff, 0xff, 0xff, 0, 0, 0, 0])
      it "encodes smalldatetime as days since 1900-01-01 and minutes" $
        toRawBytes TIDateTime4 (utc 1900 1 2 120) `shouldBe` Just (LB.pack [1, 0, 2, 0])
      it "round-trips datetime from 1753 to 9999 at 1/300 seconds" $
        property $ forAll (choose (-53690, 2958463)) $ \(d :: Integer) -> forAll (choose (0, 86400 * 300 - 1)) $ \(t :: Integer) ->
          let time = UTCTime (toEnum (fromIntegral (d + 15020))) (picosecondsToDiffTime (t * 10 ^ (12 :: Int) `div` 300))
              -- 15020: 1900-01-01 as a Modified Julian Day
              back = roundTrip TIDateTimeN8 time
          in abs (realToFrac (diffSeconds back time) :: Double) < 0.004
      it "round-trips smalldatetime from 1900 to 2079 at minutes" $
        property $ forAll (choose (0, 65535)) $ \(d :: Integer) -> forAll (choose (0, 1439)) $ \(m :: Integer) ->
          let time = UTCTime (toEnum (fromIntegral (d + 15020))) (secondsToDiffTime (m * 60))
          in roundTrip TIDateTimeN4 time `shouldBe` time
      it "converts NULL to Nothing" $
        (fromRawBytes TIDateTimeN8 Nothing :: Maybe UTCTime) `shouldBe` Nothing
      it "rejects Nothing for datetime (not nullable)" $
        shouldFail (toRawBytes TIDateTime8 (Nothing :: Maybe UTCTime))

    describe "Float / Double" $ do
      it "round-trips float" $ property $ \(d :: Double) -> roundTrip TIFltN8 d `shouldBe` d
      it "round-trips real" $ property $ \(f :: Float) -> roundTrip TIFltN4 f `shouldBe` f
      it "encodes IEEE 754 little endian" $ do
        toRawBytes TIFlt8 (1.0 :: Double) `shouldBe` Just (LB.pack [0, 0, 0, 0, 0, 0, 0xf0, 0x3f])
        toRawBytes TIFlt4 (1.0 :: Float) `shouldBe` Just (LB.pack [0, 0, 0x80, 0x3f])
      it "reads real as Double and float as Float" $ do
        (fromRawBytes TIFlt4 (toRawBytes TIFlt4 (0.5 :: Float)) :: Double) `shouldBe` 0.5
        (fromRawBytes TIFlt8 (toRawBytes TIFlt8 (0.5 :: Double)) :: Float) `shouldBe` 0.5
      it "converts NULL to Nothing and rejects Nothing for a type that is not nullable" $ do
        (fromRawBytes TIFltN8 Nothing :: Maybe Double) `shouldBe` Nothing
        toRawBytes TIFltN4 (Nothing :: Maybe Float) `shouldBe` Nothing
        shouldFail (toRawBytes TIFlt8 (Nothing :: Maybe Double))

    describe "Fixed (decimal / numeric)" $ do
      it "round-trips every precision and scale" $
        property $ forAll (choose (1, 38)) $ \(p :: Word8) -> \(i :: Integer) ->
          let x = MkFixed (i `rem` 10 ^ (fromIntegral p :: Int)) :: Fixed4
          in roundTrip (TINumericN p 4) x `shouldBe` x
      it "encodes the sign and the value little endian" $ do
        toRawBytes (TIDecimalN 9 2) (12.34 :: Fixed2) `shouldBe` Just (LB.pack [1, 0xd2, 0x04, 0, 0])
        toRawBytes (TIDecimalN 9 2) (-12.34 :: Fixed2) `shouldBe` Just (LB.pack [0, 0xd2, 0x04, 0, 0])
      it "uses the resolution of the Haskell type" $ do
        roundTrip (TIDecimalN 18 0) (123 :: Fixed0) `shouldBe` 123
        roundTrip (TIDecimalN 38 38) (0.12345678901234567890123456789012345678 :: Fixed38) `shouldBe` 0.12345678901234567890123456789012345678
      it "converts NULL to Nothing" $ do
        (fromRawBytes (TIDecimalN 9 2) Nothing :: Maybe Fixed2) `shouldBe` Nothing
        toRawBytes (TIDecimalN 9 2) (Nothing :: Maybe Fixed2) `shouldBe` Nothing
      it "rejects other types" $ shouldFail (toRawBytes TIInt4 (1 :: Fixed2))

    describe "UUID" $ do
      it "encodes the first three groups little endian" $
        toRawBytes TIGUID uuid `shouldBe` Just (LB.pack [0x33, 0x22, 0x11, 0x00, 0x55, 0x44, 0x77, 0x66, 0x88, 0x99, 0xaa, 0xbb, 0xcc, 0xdd, 0xee, 0xff])
      it "round-trips" $ property $ \(a, b, c, d) ->
        let u = UUID.fromWords a b c d in roundTrip TIGUID u `shouldBe` u
      it "converts NULL to Nothing" $ (fromRawBytes TIGUID Nothing :: Maybe UUID.UUID) `shouldBe` Nothing
      it "rejects other types" $ shouldFail (toRawBytes (TIBigBinary 16) uuid)

    describe "ByteString" $ do
      let byteTypes = [ TIChar 10, TIVarChar 10, TIBigChar 10 col, TIBigVarChar 10 col, TIText 10 col
                      , TIBinary 10, TIVarBinary 10, TIBigBinary 10, TIBigVarBinary 10, TIImage 10 ]
      it "passes the bytes through for every character and binary type" $
        property $ \(ws :: [Word8]) -> forAll (elements byteTypes) $ \ti -> do
          let bs = B.pack ws
          roundTrip ti bs `shouldBe` bs
          roundTrip ti (LB.fromStrict bs) `shouldBe` LB.fromStrict bs
          roundTrip ti (Just bs) `shouldBe` Just bs
      it "converts NULL to Nothing" $ do
        (fromRawBytes (TIBigVarBinary 10) Nothing :: Maybe B.ByteString) `shouldBe` Nothing
        (fromRawBytes (TIImage 10) Nothing :: Maybe LB.ByteString) `shouldBe` Nothing
      it "rejects NULL for a non-Maybe type and the Unicode types" $ do
        shouldFail (fromRawBytes (TIBigVarBinary 10) Nothing :: B.ByteString)
        shouldFail (toRawBytes (TINVarChar 10 col) ("a" :: B.ByteString))

    describe "Text / String" $ do
      let textTypes = [TINChar 10 col, TINVarChar 10 col, TINText 10 col]
      it "round-trips Unicode text (UTF-16LE) for the Unicode types" $
        property $ \(s :: String) -> forAll (elements textTypes) $ \ti -> do
          let t = T.pack s
          roundTrip ti t `shouldBe` t
          roundTrip ti (LT.fromStrict t) `shouldBe` LT.fromStrict t
          roundTrip ti (T.unpack t) `shouldBe` T.unpack t
          roundTrip ti (Just t) `shouldBe` Just t
      it "encodes UTF-16LE, a surrogate pair as 4 bytes" $ do
        toRawBytes (TINVarChar 10 col) ("aあ" :: T.Text) `shouldBe` Just (LB.pack [0x61, 0, 0x42, 0x30])
        toRawBytes (TINVarChar 10 col) ("\x1F600" :: T.Text) `shouldBe` Just (LB.pack [0x3d, 0xd8, 0x00, 0xde])
      it "converts NULL to Nothing" $ do
        (fromRawBytes (TINVarChar 10 col) Nothing :: Maybe T.Text) `shouldBe` Nothing
        (fromRawBytes (TINText 10 col) Nothing :: Maybe String) `shouldBe` Nothing
        toRawBytes (TINVarChar 10 col) (Nothing :: Maybe LT.Text) `shouldBe` Nothing
      it "rejects NULL for a non-Maybe type, and the non-Unicode types to write" $ do
        shouldFail (T.length (fromRawBytes (TINVarChar 10 col) Nothing :: T.Text))
        shouldFail (toRawBytes (TIBigVarChar 10 col) ("a" :: T.Text))
        shouldFail (T.length (fromRawBytes (TIVarChar 10) (Just "a") :: T.Text))
      it "reads the non-Unicode types in the code page of the collation" $ do
        -- the LCID and flags (little endian on the wire) and the sort id
        let coll le sortId = Collation (byteSwap32 le) sortId
            latin1 = coll 0x00d00409 52      -- SQL_Latin1_General_CP1_CI_AS
            japanese = coll 0x00d00411 0     -- Japanese_CI_AS
            utf8 = coll 0x04d00409 0         -- Latin1_General_100_CI_AS_SC_UTF8
            sjis = Just (LB.pack [0x82, 0xa0, 0x93, 0xfa])
        forM_ [TIBigVarChar 10 japanese, TIBigChar 10 japanese, TIText 16 japanese] $ \ti -> do
          (fromRawBytes ti sjis :: T.Text) `shouldBe` "あ日"
          (fromRawBytes ti sjis :: LT.Text) `shouldBe` "あ日"
          (fromRawBytes ti sjis :: String) `shouldBe` "あ日"
          (fromRawBytes ti sjis :: Maybe T.Text) `shouldBe` Just "あ日"
          (fromRawBytes ti sjis :: Maybe LT.Text) `shouldBe` Just "あ日"
          (fromRawBytes ti sjis :: Maybe String) `shouldBe` Just "あ日"
          (fromRawBytes ti Nothing :: Maybe T.Text) `shouldBe` Nothing
        (fromRawBytes (TIBigVarChar 10 latin1) (Just (LB.pack [0x63, 0x61, 0x66, 0xe9, 0x80])) :: T.Text) `shouldBe` "caf\xe9\x20ac"
        (fromRawBytes (TIBigVarChar 10 utf8) (Just (LB.pack [0xe6, 0x97, 0xa5])) :: T.Text) `shouldBe` "日"
        (fromRawBytes (TIBigVarChar 0xffff japanese) (Just (LB.pack [])) :: T.Text) `shouldBe` ""
  where
    diffSeconds a b = utctDayTime a - utctDayTime b + fromIntegral (fromEnum (utctDay a) - fromEnum (utctDay b)) * 86400
