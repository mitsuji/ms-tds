{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Data types, tokens and client messages of TDS 7.2 - 7.4.
module Tds74Spec (spec) where

import Test.Hspec
import Test.QuickCheck hiding (Fixed)

import Control.Exception (evaluate, ErrorCall)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Binary (encode, get)
import Data.Binary.Get (runGet, runGetOrFail)
import qualified Data.Binary.Get as G
import Data.Binary.Put (runPut)
import Data.Fixed (Fixed(..), Pico, E2)
import Data.Int (Int64)
import Data.Time
import Data.Word (Word8, Word32)

import Database.Tds.Message
import Database.Tds.Message.DataStream (getRawBytes, putRawBytes)

import DataStreamSpec (col)
import TokenSpec (le16, le32, bVarChar, usVarChar)


le64 :: Integral a => a -> [Word8]
le64 n = [ fromIntegral (fromIntegral n `div` (256 ^ k) :: Integer) | k <- [0 .. 7 :: Int] ]

utf16 :: T.Text -> [Word8]
utf16 = B.unpack . T.encodeUtf16LE

withLength :: Word8 -> [Word8] -> [Word8]
withLength token body = token : le16 (length body) <> body

decodeV :: Word32 -> [Word8] -> Either String [TokenStream]
decodeV v bs = case runGetOrFail (getTokenStreamsWith v) (LB.pack bs) of
  Left (_, _, e) -> Left e
  Right (_, _, TokenStreams ts) -> Right ts

infix 1 `shouldDecodeTo`
shouldDecodeTo :: [Word8] -> [TokenStream] -> Expectation
shouldDecodeTo bs ts = fmap (map show) (decodeV tdsVersion74 bs) `shouldBe` Right (map show ts)

-- | Read the tokens one at a time with 'getTokenStream' (TDS 7.4).
oneByOne :: [Word8] -> [TokenStream]
oneByOne = go (tokenParserState tdsVersion74) . LB.pack
  where
    go s bs | LB.null bs = []
            | otherwise = case runGetOrFail (getTokenStream s) bs of
                Right (rest, _, (t, s')) -> t : go s' rest
                Left (_, _, e) -> error e

done74 :: [Word8]
done74 = [0xfd, 0, 0, 0, 0] <> le64 (0 :: Int)

doneT :: TokenStream
doneT = TSDone (Done 0 0 0)

decodeTypeInfo :: [Word8] -> Either String TypeInfo
decodeTypeInfo bs = case runGetOrFail get (LB.pack bs) of
  Left (_, _, e) -> Left e
  Right (rest, _, x) | LB.null rest -> Right x
                     | otherwise -> Left "trailing bytes"

encodeRaw :: TypeInfo -> RawBytes -> LB.ByteString
encodeRaw ti rb = runPut (putRawBytes ti rb)

roundTrip :: Data a => TypeInfo -> a -> a
roundTrip ti x = fromRawBytes ti (toRawBytes ti x)

shouldFail :: a -> Expectation
shouldFail x = evaluate x `shouldThrow` (\(_ :: ErrorCall) -> True)

-- | Times truncated to the scale (fractional digits of a second).
truncateTo :: Word8 -> TimeOfDay -> TimeOfDay
truncateTo s (TimeOfDay h m sec) =
  let unit = 10 ^ (12 - fromIntegral s :: Int) :: Integer
      MkFixed ps = sec
  in TimeOfDay h m (MkFixed (ps - ps `mod` unit))

genTimeOfDay :: Gen TimeOfDay
genTimeOfDay = do
  h <- choose (0, 23)
  m <- choose (0, 59)
  ps <- choose (0, 60 * 10 ^ (12 :: Int) - 1)
  return $ TimeOfDay h m (MkFixed ps :: Pico)

genDay :: Gen Day
genDay = (\n -> addDays n (fromGregorian 1 1 1)) <$> choose (0, 3652058)

timeLength :: Word8 -> Int
timeLength s | s <= 2 = 3
             | s <= 4 = 4
             | otherwise = 5

-- | sql_variant value: base type, properties, value
sqlVariant :: [Word8] -> [Word8] -> [Word8] -> RawBytes
sqlVariant base props value = Just (B.pack (base <> [fromIntegral (length props)] <> props <> value))


spec :: Spec
spec = do
  describe "TYPE_INFO (TDS 7.2 - 7.3)" $ do
    let cases = [ (TIXml Nothing, [0xf1, 0])
                , (TIXml (Just ("db", "dbo", "coll")), [0xf1, 1] <> bVarChar "db" <> bVarChar "dbo" <> usVarChar "coll")
                , (TIUdt 0xffff "db" "dbo" "point" "Point, asm", [0xf0, 0xff, 0xff] <> bVarChar "db" <> bVarChar "dbo" <> bVarChar "point" <> usVarChar "Point, asm")
                , (TIVariant 8016, [0x62] <> le32 (8016 :: Int))
                , (TIDate, [0x28]), (TITime 7, [0x29, 7]), (TIDateTime2 3, [0x2a, 3]), (TIDateTimeOffset 0, [0x2b, 0])
                , (TINVarChar 0xffff col, [0xe7, 0xff, 0xff, 0x09, 0x04, 0xd0, 0x00, 0x34]) ]
    it "encodes and decodes every type" $
      mapM_ (\(ti, bs) -> do
               (show ti, LB.unpack (encode ti)) `shouldBe` (show ti, bs)
               fmap show (decodeTypeInfo bs) `shouldBe` Right (show ti)) cases
    it "marks the (max) types, xml and UDT as PLP" $ do
      map isPLP [TIBigVarChar 0xffff col, TINVarChar 0xffff col, TIBigVarBinary 0xffff, TIXml Nothing, TIUdt 0 "" "" "" ""]
        `shouldBe` replicate 5 True
      map isPLP [TIBigVarChar 8000 col, TINVarChar 4000 col, TIBigVarBinary 8000, TINText 0 col, TIImage 0]
        `shouldBe` replicate 5 False

  describe "PLP values" $ do
    let nvmax = TINVarChar 0xffff col
    it "round-trips any value" $
      property $ \(m :: Maybe [Word8]) -> do
        let rb = B.pack <$> m
        runGet (getRawBytes nvmax) (encodeRaw nvmax rb) `shouldBe` rb
    it "encodes the total length, the chunks and the terminator" $ do
      LB.unpack (encodeRaw nvmax (Just "ab")) `shouldBe` le64 (2 :: Int) <> le32 (2 :: Int) <> [0x61, 0x62] <> le32 (0 :: Int)
      LB.unpack (encodeRaw nvmax (Just "")) `shouldBe` le64 (0 :: Int) <> le32 (0 :: Int)
      LB.unpack (encodeRaw nvmax Nothing) `shouldBe` replicate 8 0xff
    it "reads several chunks and an unknown total length" $
      runGet (getRawBytes (TIBigVarBinary 0xffff))
        (LB.pack ([0xfe] <> replicate 7 0xff <> le32 (1 :: Int) <> [1] <> le32 (2 :: Int) <> [2, 3] <> le32 (0 :: Int)))
        `shouldBe` Just (B.pack [1, 2, 3])
    it "converts to Text, ByteString and String" $ do
      (fromRawBytes nvmax (Just (B.pack (utf16 "あ"))) :: T.Text) `shouldBe` "あ"
      (fromRawBytes (TIBigVarBinary 0xffff) (Just "x") :: B.ByteString) `shouldBe` "x"
      (fromRawBytes (TIXml Nothing) (Just (B.pack (utf16 "<a/>"))) :: String) `shouldBe` "<a/>"

  describe "sql_variant values" $ do
    it "reads the length (4 bytes, 0 is NULL)" $ do
      runGet (getRawBytes (TIVariant 8016)) (LB.pack (le32 (0 :: Int))) `shouldBe` Nothing
      runGet (getRawBytes (TIVariant 8016)) (LB.pack (le32 (3 :: Int) <> [0x30, 0, 7])) `shouldBe` Just (B.pack [0x30, 0, 7])
    it "unwraps NULL" $ show (unwrapVariant (TIVariant 8016) Nothing) `shouldBe` show (TINull, Nothing :: RawBytes)
    it "unwraps fixed length types" $ do
      let (ti, rb) = unwrapVariant (TIVariant 8016) (sqlVariant [0x7f] [] (le64 (-3 :: Int)))
      (fromRawBytes ti rb :: Int) `shouldBe` (-3)
      let (ti', rb') = unwrapVariant (TIVariant 8016) (sqlVariant [0x32] [] [1])
      (fromRawBytes ti' rb' :: Bool) `shouldBe` True
    it "unwraps decimal and numeric with precision and scale" $ do
      let (ti, rb) = unwrapVariant (TIVariant 8016) (sqlVariant [0x6a] [9, 2] [1, 0xd2, 0x04, 0, 0])
      show ti `shouldBe` show (TIDecimalN 9 2)
      (fromRawBytes ti rb :: Fixed E2) `shouldBe` 12.34
      show (fst (unwrapVariant (TIVariant 8016) (sqlVariant [0x6c] [5, 0] [1, 1, 0, 0, 0]))) `shouldBe` show (TINumericN 5 0)
    it "unwraps character types with the collation" $ do
      let (ti, rb) = unwrapVariant (TIVariant 8016) (sqlVariant [0xe7] ([20, 0] <> [0x09, 0x04, 0xd0, 0x00, 0x34]) (utf16 "abc"))
      show ti `shouldBe` show (TINVarChar 20 col)
      (fromRawBytes ti rb :: T.Text) `shouldBe` "abc"
      map (\b -> show (fst (unwrapVariant (TIVariant 8016) (sqlVariant [b] ([20, 0] <> [0x09, 0x04, 0xd0, 0x00, 0x34]) []))))
          [0xa7, 0xaf, 0xef]
        `shouldBe` map show [TIBigVarChar 20 col, TIBigChar 20 col, TINChar 20 col]
    it "unwraps binary types, uniqueidentifier and the date and time types" $ do
      show (fst (unwrapVariant (TIVariant 8016) (sqlVariant [0xa5] [10, 0] [1]))) `shouldBe` show (TIBigVarBinary 10)
      show (fst (unwrapVariant (TIVariant 8016) (sqlVariant [0xad] [10, 0] [1]))) `shouldBe` show (TIBigBinary 10)
      show (fst (unwrapVariant (TIVariant 8016) (sqlVariant [0x24] [] (replicate 16 0)))) `shouldBe` show TIGUID
      show (fst (unwrapVariant (TIVariant 8016) (sqlVariant [0x29] [3] [0, 0, 0, 0]))) `shouldBe` show (TITime 3)
      show (fst (unwrapVariant (TIVariant 8016) (sqlVariant [0x2a] [7] (replicate 8 0)))) `shouldBe` show (TIDateTime2 7)
      show (fst (unwrapVariant (TIVariant 8016) (sqlVariant [0x2b] [0] (replicate 8 0)))) `shouldBe` show (TIDateTimeOffset 0)
      let (ti, rb) = unwrapVariant (TIVariant 8016) (sqlVariant [0x28] [] [0x80, 0x46, 0x0b])
      (fromRawBytes ti rb :: Day) `shouldBe` fromGregorian 2024 2 29
    it "converts NULL of any type to Nothing" $ do
      let (ti, rb) = unwrapVariant (TIVariant 8016) Nothing
      (fromRawBytes ti rb :: Maybe Day) `shouldBe` Nothing
      (fromRawBytes ti rb :: Maybe UTCTime) `shouldBe` Nothing
      (fromRawBytes ti rb :: Maybe LocalTime) `shouldBe` Nothing
    it "leaves other types as they are" $
      show (unwrapVariant TIInt4 (Just "abcd")) `shouldBe` show (TIInt4, Just ("abcd" :: LB.ByteString))

  describe "date and time (TDS 7.3)" $ do
    it "encodes date as 3 bytes of days since 0001-01-01" $ do
      toRawBytes TIDate (fromGregorian 1 1 1) `shouldBe` Just (B.pack [0, 0, 0])
      toRawBytes TIDate (fromGregorian 1 1 2) `shouldBe` Just (B.pack [1, 0, 0])
    it "round-trips date from 0001 to 9999" $
      forAll genDay $ \d -> roundTrip TIDate d `shouldBe` d
    it "uses 3, 4 or 5 bytes for time by the scale" $
      mapM_ (\s -> fmap B.length (toRawBytes (TITime s) (TimeOfDay 1 2 3)) `shouldBe` Just (fromIntegral (timeLength s))) [0 .. 7]
    it "round-trips time, truncated to the scale" $
      forAll (choose (0, 7)) $ \s -> forAll genTimeOfDay $ \t ->
        roundTrip (TITime s) t `shouldBe` truncateTo s t
    it "encodes time(7) in units of 100 ns" $
      toRawBytes (TITime 7) (TimeOfDay 0 0 0.0000001) `shouldBe` Just (B.pack [1, 0, 0, 0, 0])
    it "round-trips datetime2 at every scale" $
      forAll (choose (0, 7)) $ \s -> forAll genDay $ \d -> forAll genTimeOfDay $ \t -> do
        let lt = LocalTime d t
        fmap B.length (toRawBytes (TIDateTime2 s) lt) `shouldBe` Just (fromIntegral (timeLength s + 3))
        roundTrip (TIDateTime2 s) lt `shouldBe` LocalTime d (truncateTo s t)
    it "round-trips datetimeoffset with negative and positive offsets" $
      forAll (choose (-840, 840)) $ \off -> forAll genTimeOfDay $ \t -> do
        let zt = ZonedTime (LocalTime (fromGregorian 2024 6 30) (truncateTo 7 t)) (minutesToTimeZone off)
            zt' = roundTrip (TIDateTimeOffset 7) zt
        (zonedTimeToUTC zt', timeZoneMinutes (zonedTimeZone zt')) `shouldBe` (zonedTimeToUTC zt, off)
    it "reads datetime and datetime2 as LocalTime and datetimeoffset as UTCTime" $ do
      (fromRawBytes TIDateTime8 (Just (B.replicate 8 0)) :: LocalTime) `shouldBe` LocalTime (fromGregorian 1900 1 1) midnight
      let zt = ZonedTime (LocalTime (fromGregorian 2024 1 1) (TimeOfDay 9 0 0)) (hoursToTimeZone 9)
      (fromRawBytes (TIDateTimeOffset 0) (toRawBytes (TIDateTimeOffset 0) zt) :: UTCTime) `shouldBe` UTCTime (fromGregorian 2024 1 1) 0
    it "converts NULL to Nothing" $ do
      (fromRawBytes TIDate Nothing :: Maybe Day) `shouldBe` Nothing
      (fromRawBytes (TITime 7) Nothing :: Maybe TimeOfDay) `shouldBe` Nothing
      (fromRawBytes (TIDateTime2 7) Nothing :: Maybe LocalTime) `shouldBe` Nothing
      fmap show (fromRawBytes (TIDateTimeOffset 7) Nothing :: Maybe ZonedTime) `shouldBe` Nothing
      toRawBytes TIDate (Nothing :: Maybe Day) `shouldBe` Nothing
    it "rejects NULL for a non-Maybe type and other types" $ do
      shouldFail (fromRawBytes TIDate Nothing :: Day)
      shouldFail (toRawBytes TIInt4 (fromGregorian 2024 1 1))
      shouldFail (toRawBytes TIDate (TimeOfDay 0 0 0))
      shouldFail (toRawBytes (TITime 7) (LocalTime (fromGregorian 2024 1 1) midnight))

  describe "tokens (TDS 7.2 - 7.4)" $ do
    it "reads 8 byte row counts of DONE, DONEINPROC and DONEPROC" $
      ([0xff, 0x11, 0, 0xc1, 0] <> le64 (5000000000 :: Int64) <> [0xfe, 0x01, 0, 0, 0] <> le64 (0 :: Int) <> done74)
        `shouldDecodeTo` [TSDoneInProc (Done 0x11 0xc1 5000000000), TSDoneProc (Done 1 0 0), doneT]
    it "reads ERROR and INFO with a 4 byte line number" $
      withLength 0xaa (le32 (50000 :: Int) <> [1, 16] <> usVarChar "boom" <> bVarChar "srv" <> bVarChar "" <> le32 (70000 :: Int)) <> done74
        `shouldDecodeTo` [TSError (Info 50000 1 16 "boom" "srv" "" 70000), doneT]
    it "reads RETURNVALUE and COLMETADATA with a 4 byte user type" $ do
      ([0xac] <> le16 (1 :: Int) <> bVarChar "@o" <> [1] <> le32 (0x12345 :: Int) <> le16 (0 :: Int) <> [0x26, 4, 4] <> le32 (9 :: Int) <> done74)
        `shouldDecodeTo` [TSReturnValue (ReturnValue 1 "@o" 1 0x12345 0 TIIntN4 (Just (B.pack (le32 (9 :: Int))))), doneT]
      ([0x81] <> le16 (1 :: Int) <> le32 (0x12345 :: Int) <> le16 (1 :: Int) <> [0x38] <> bVarChar "c" <> done74)
        `shouldDecodeTo` [TSColMetaData (Just (ColMetaData [MetaColumnData 0x12345 1 TIInt4 Nothing "c"])), doneT]
    it "reads the multi-part table name of a text column" $
      ([0x81] <> le16 (1 :: Int) <> le32 (0 :: Int) <> le16 (1 :: Int) <> [0x23] <> le32 (0x7fffffff :: Int) <> [0x09, 0x04, 0xd0, 0x00, 0x34]
       <> [2] <> usVarChar "dbo" <> usVarChar "t" <> bVarChar "c" <> done74)
        `shouldDecodeTo` [TSColMetaData (Just (ColMetaData [MetaColumnData 0 1 (TIText 0x7fffffff col) (Just "dbo.t") "c"])), doneT]
    it "reads NBCROW with more than 8 columns and NULL text" $ do
      let n = 9 :: Int
          meta = [0x81] <> le16 n <> concat (replicate (n - 1) (le32 (0 :: Int) <> le16 (1 :: Int) <> [0x26, 4] <> bVarChar "i"))
                 <> le32 (0 :: Int) <> le16 (1 :: Int) <> [0x23] <> le32 (0x7fffffff :: Int) <> [0x09, 0x04, 0xd0, 0x00, 0x34] <> [1] <> usVarChar "t" <> bVarChar "x"
          -- columns 0 and 8 (the text column) are NULL
          row = [0xd2, 0x01, 0x01] <> concat [ [4] <> le32 i | i <- [1 .. 7 :: Int] ]
      case decodeV tdsVersion74 (meta <> row <> done74) of
        Right [_, TSRow cols, _] -> map show cols `shouldBe`
          map show ([RCDOrdinal Nothing] <> [ RCDOrdinal (Just (B.pack (le32 i))) | i <- [1 .. 7 :: Int] ] <> [RCDLarge Nothing Nothing Nothing])
        other -> expectationFailure (show other)
    it "fails on NBCROW without COLMETADATA" $
      decodeV tdsVersion74 ([0xd2, 0] <> done74) `shouldSatisfy` either (const True) (const False)
    it "reads FEATUREEXTACK" $
      ([0xae, 0x02] <> le32 (0 :: Int) <> [0x05] <> le32 (2 :: Int) <> [1, 2] <> [0xff] <> done74)
        `shouldDecodeTo` [TSFeatureExtAck [(0x02, ""), (0x05, B.pack [1, 2])], doneT]
    it "reads FEDAUTHINFO (STS URL and SPN)" $ do
      let sts = utf16 "https://login.example/"
          spn = utf16 "https://database.windows.net/"
          hdr = 4 + 2 * 9
          body = le32 (2 :: Int) <> [0x01] <> le32 (length sts) <> le32 hdr <> [0x02] <> le32 (length spn) <> le32 (hdr + length sts) <> sts <> spn
      ([0xee] <> le32 (length body) <> body <> done74)
        `shouldDecodeTo` [TSFedAuthInfo [(1, "https://login.example/"), (2, "https://database.windows.net/")], doneT]
    it "reads SESSIONSTATE" $
      ([0xe4] <> le32 (3 :: Int) <> [1, 2, 3] <> done74) `shouldDecodeTo` [TSSessionState (B.pack [1, 2, 3]), doneT]
    it "reads ENVCHANGE of every type" $ do
      let env t body = withLength 0xe3 (t : body)
          bVarByte bs = fromIntegral (length bs) : bs
      env 1 (bVarChar "db" <> bVarChar "master") <> env 2 (bVarChar "us_english" <> bVarChar "")
        <> env 7 (bVarByte [9, 4, 0xd0, 0, 0x34] <> bVarByte []) <> env 8 (bVarByte (le64 (77 :: Int)) <> bVarByte [])
        <> env 9 (bVarByte [] <> bVarByte (le64 (77 :: Int))) <> env 13 (bVarChar "mirror" <> bVarChar "")
        <> env 15 (le32 (2 :: Int) <> [1, 2] <> [0]) <> env 18 (bVarByte [] <> bVarByte [])
        <> env 19 (bVarChar "inst" <> bVarChar "") <> env 99 [1, 2, 3] <> done74
        `shouldDecodeTo` [ TSEnvChange 1 (T.encodeUtf16LE "db") (T.encodeUtf16LE "master")
                         , TSEnvChange 2 (T.encodeUtf16LE "us_english") ""
                         , TSEnvChange 7 (B.pack [9, 4, 0xd0, 0, 0x34]) ""
                         , TSEnvChange 8 (B.pack (le64 (77 :: Int))) ""
                         , TSEnvChange 9 "" (B.pack (le64 (77 :: Int)))
                         , TSEnvChange 13 (T.encodeUtf16LE "mirror") ""
                         , TSEnvChange 15 (B.pack [1, 2]) ""
                         , TSEnvChange 18 "" ""
                         , TSEnvChange 19 (T.encodeUtf16LE "inst") ""
                         , TSEnvChange 99 (B.pack [1, 2, 3]) ""
                         , doneT ]
    it "reads routing information and rejects an unknown protocol" $ do
      routingInfo (B.pack ([0] <> le16 (1433 :: Int) <> usVarChar "host")) `shouldBe` Just (1433, "host")
      routingInfo (B.pack ([1] <> le16 (1433 :: Int) <> usVarChar "host")) `shouldBe` Nothing
      routingInfo (B.pack [0, 1]) `shouldBe` Nothing
    it "reads TDS 7.1 sizes before LOGINACK and TDS 7.4 sizes after it" $
      case decodeV tdsVersion71 ([0xff, 1, 0, 0, 0] <> le32 (3 :: Int)
                                 <> withLength 0xad ([1, 0x74, 0, 0, 4] <> bVarChar "Microsoft SQL Server\0\0" <> [16, 0, 0, 0])
                                 <> [0xfd, 0, 0, 0, 0] <> le64 (5000000000 :: Int64)) of
        Right [TSDoneInProc (Done _ _ a), TSLoginAck _ v _ _, TSDone (Done _ _ b)] -> (a, v, b) `shouldBe` (3, tdsVersion74, 5000000000)
        other -> expectationFailure (show other)
    it "reads one token at a time, keeping the version and the columns" $ do
      let bs = LB.pack ([0x81] <> le16 (1 :: Int) <> le32 (0 :: Int) <> le16 (0 :: Int) <> [0x38] <> bVarChar "c"
                        <> [0xd1] <> le32 (5 :: Int) <> done74)
          Right (rest1, _, (t1, s1)) = runGetOrFail (getTokenStream (tokenParserState tdsVersion74)) bs
          Right (rest2, _, (t2, s2)) = runGetOrFail (getTokenStream s1) rest1
          Right (rest3, _, (t3, _)) = runGetOrFail (getTokenStream s2) rest2
      map show [t1, t2, t3] `shouldBe` map show [ TSColMetaData (Just (ColMetaData [MetaColumnData 0 0 TIInt4 Nothing "c"]))
                                                , TSRow [RCDOrdinal (Just (B.pack (le32 (5 :: Int))))], doneT ]
      rest3 `shouldBe` ""
    it "reads the rows of each result set with its own columns, one token at a time" $ do
      let ints = [0x81] <> le16 (1 :: Int) <> le32 (0 :: Int) <> le16 (0 :: Int) <> [0x38] <> bVarChar "i"
          nvar = [0x81] <> le16 (2 :: Int)
                 <> le32 (0 :: Int) <> le16 (1 :: Int) <> [0xe7, 20, 0, 0x09, 0x04, 0xd0, 0x00, 0x34] <> bVarChar "s"
                 <> le32 (0 :: Int) <> le16 (1 :: Int) <> [0x26, 8] <> bVarChar "b"
          tokens = ints <> [0xd1] <> le32 (5 :: Int) <> [0xfd, 1, 0, 0, 0] <> le64 (1 :: Int)
                   <> nvar <> [0xd1] <> le16 (4 :: Int) <> utf16 "ab" <> [8] <> le64 (9 :: Int)
                   <> [0xd2, 0x01] <> [8] <> le64 (7 :: Int)               -- NBCROW: the first column NULL
                   <> [0xd2, 0x02] <> le16 (2 :: Int) <> utf16 "c"          -- NBCROW: the second column NULL
                   <> ints <> [0xd1] <> le32 (6 :: Int) <> done74
      map show (oneByOne tokens) `shouldBe` map show
        [ TSColMetaData (Just (ColMetaData [MetaColumnData 0 0 TIInt4 Nothing "i"]))
        , TSRow [RCDOrdinal (Just (B.pack (le32 (5 :: Int))))]
        , TSDone (Done 1 0 1)
        , TSColMetaData (Just (ColMetaData [MetaColumnData 0 1 (TINVarChar 20 col) Nothing "s", MetaColumnData 0 1 TIIntN8 Nothing "b"]))
        , TSRow [RCDOrdinal (Just (B.pack (utf16 "ab"))), RCDOrdinal (Just (B.pack (le64 (9 :: Int))))]
        , TSRow [RCDOrdinal Nothing, RCDOrdinal (Just (B.pack (le64 (7 :: Int))))]
        , TSRow [RCDOrdinal (Just (B.pack (utf16 "c"))), RCDOrdinal Nothing]
        , TSColMetaData (Just (ColMetaData [MetaColumnData 0 0 TIInt4 Nothing "i"]))
        , TSRow [RCDOrdinal (Just (B.pack (le32 (6 :: Int))))]
        , doneT ]
    it "keeps the columns over LOGINACK and COLMETADATA without columns" $ do
      let ints = [0x81] <> le16 (1 :: Int) <> le32 (0 :: Int) <> le16 (0 :: Int) <> [0x38] <> bVarChar "i"
          loginAck = withLength 0xad ([1, 0x74, 0, 0, 4] <> bVarChar "Microsoft SQL Server\0\0" <> [16, 0, 0, 0])
          tokens = ints <> loginAck <> [0xd1] <> le32 (5 :: Int) <> [0x81, 0xff, 0xff] <> [0xd1] <> le32 (6 :: Int) <> done74
      map show (drop 2 (oneByOne tokens)) `shouldBe` map show
        [ TSRow [RCDOrdinal (Just (B.pack (le32 (5 :: Int))))], TSColMetaData Nothing
        , TSRow [RCDOrdinal (Just (B.pack (le32 (6 :: Int))))], doneT ]
    it "reads a value as a slice of the input (strict bytes)" $
      case runGetOrFail (getRawBytes (TIBigVarBinary 8000)) (LB.fromChunks [B.pack [3, 0, 1], B.pack [2, 3, 4]]) of
        Right (rest, _, rb) -> (rb, rest) `shouldBe` (Just (B.pack [1, 2, 3]), LB.pack [4])
        Left (_, _, e) -> expectationFailure e

  describe "client messages (TDS 7.2+)" $ do
    it "separates RPC batches with 0xff and puts ALL_HEADERS first" $ do
      let b = RpcReqBatchProcId 10 0 []
          bs = LB.unpack $ runPut $ putClientMessage 4096 $ CMRpcRequestH (transactionHeaders 0x1122334455667788) (RpcRequest [b, b])
          body = drop 8 bs
      take 1 bs `shouldBe` [0x03]
      take 4 body `shouldBe` le32 (22 :: Int)
      drop 22 body `shouldBe` [0xff, 0xff, 10, 0, 0, 0, 0xff, 0xff, 0xff, 10, 0, 0, 0]
    it "puts cbSSPILong into LOGIN7 of TDS 7.2+" $ do
      let l = defaultLogin7 { l7TdsVersion = tdsVersion72, l7UserName = "u" }
          bs = encode l
      fromIntegral (runGet G.getWord32le bs) `shouldBe` LB.length bs
      runGet (G.skip 36 >> G.getWord16le) bs `shouldBe` 94
    it "encodes FEDAUTH_TOKEN with and without a nonce" $ do
      let token = B.pack [1, 2, 3, 4]
          msg n = drop 8 (LB.unpack (runPut (putClientMessage 4096 (CMFedAuthToken token n))))
      msg Nothing `shouldBe` le32 (8 :: Int) <> le32 (4 :: Int) <> [1, 2, 3, 4]
      msg (Just (B.replicate 32 9)) `shouldBe` le32 (40 :: Int) <> le32 (4 :: Int) <> [1, 2, 3, 4] <> replicate 32 9
