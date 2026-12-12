{-# LANGUAGE OverloadedStrings #-}
module MessageSpec (spec) where

import Test.Hspec

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import Data.Binary (encode, get)
import Data.Binary.Get (runGetOrFail)

import Data.Binary.Get (runGet, getWord32le, getWord16le, getWord16be, getWord8, skip)
import Data.Word (Word8)
import Data.Binary.Put (runPut)
import qualified Data.Binary.Put
import Data.Bits ((.&.))
import qualified Data.Text.Encoding as TE
import Data.Time (Day, fromGregorian, LocalTime(..), TimeOfDay(..), ZonedTime(..), zonedTimeToUTC, UTCTime(..))

import Database.Tds.Message

decodeEither :: LB.ByteString -> Either String TokenStreams
decodeEither bs = case runGetOrFail get bs of
  Left (_,_,e) -> Left e
  Right (_,_,x) -> Right x

decodePrelogin :: LB.ByteString -> Either String Prelogin
decodePrelogin bs = case runGetOrFail get bs of
  Left (_,_,e) -> Left e
  Right (_,_,x) -> Right x

doneFinal :: B.ByteString
doneFinal = B.pack [0xfd, 0,0, 0,0, 0,0,0,0]

spec :: Spec
spec = do
  describe "putBulkLoadMessage" $ do
    let coll = Collation 0x0904d000 0x34
        cols = [BulkColumn "id" 0x0008 TIInt4, BulkColumn "n" 0x0009 (TINVarChar 0xffff coll)]
        rows = [[Just "\x01\x00\x00\x00", Just "a\x00"], [Just "\x02\x00\x00\x00", Nothing]]
        body ver = LB.drop 8 $ runPut (putBulkLoadMessage 4096 ver (BulkLoad cols rows))
    it "is a message of packet type 0x07" $ do
      let bs = runPut (putBulkLoadMessage 4096 tdsVersion74 (BulkLoad cols rows))
      LB.take 2 bs `shouldBe` LB.pack [0x07, 0x01]
    it "TDS 7.4: COLMETADATA (4 byte UserType), ROW (PLP of unknown length), DONE (8 byte count)" $
      body tdsVersion74 `shouldBe` LB.concat
        [ LB.pack [0x81, 2,0]
        , LB.pack [0,0,0,0, 0x08,0x00, 0x38, 2], "i\0d\0"
        , LB.pack [0,0,0,0, 0x09,0x00, 0xe7, 0xff,0xff, 0x09,0x04,0xd0,0x00,0x34, 1], "n\0"
        , LB.pack [0xd1, 1,0,0,0, 0xfe,0xff,0xff,0xff,0xff,0xff,0xff,0xff, 2,0,0,0], "a\0", LB.pack [0,0,0,0]
        , LB.pack [0xd1, 2,0,0,0, 0xff,0xff,0xff,0xff,0xff,0xff,0xff,0xff]
        , LB.pack [0xfd, 0,0, 0,0, 0,0,0,0,0,0,0,0] ]
    it "TDS 7.1: 2 byte UserType and 4 byte row count" $ do
      let b = body tdsVersion71
      LB.take 9 b `shouldBe` LB.pack [0x81, 2,0, 0,0, 0x08,0x00, 0x38, 2]
      LB.drop (LB.length b - 9) b `shouldBe` LB.pack [0xfd, 0,0, 0,0, 0,0,0,0]
    it "text / image: an empty TableName, a text pointer and a timestamp before the data, NULL as an empty text pointer" $ do
      let lob = [BulkColumn "t" 0x0009 (TIText 0x7fffffff coll), BulkColumn "im" 0x0009 (TIImage 0x7fffffff)]
          ptr = LB.pack (16 : replicate 24 0xff)
          b ver = LB.drop 8 $ runPut (putBulkLoadMessage 4096 ver (BulkLoad lob [[Just "ab", Just "\x01"], [Nothing, Nothing]]))
          rows = LB.concat
            [ LB.pack [0xd1], ptr, LB.pack [2,0,0,0], "ab", ptr, LB.pack [1,0,0,0, 1]
            , LB.pack [0xd1, 0, 0] ]
      b tdsVersion74 `shouldBe` LB.concat
        [ LB.pack [0x81, 2,0]
        , LB.pack [0,0,0,0, 0x09,0x00, 0x23, 0xff,0xff,0xff,0x7f, 0x09,0x04,0xd0,0x00,0x34, 0,0, 1], "t\0"
        , LB.pack [0,0,0,0, 0x09,0x00, 0x22, 0xff,0xff,0xff,0x7f, 0,0, 2], "i\0m\0"
        , rows
        , LB.pack [0xfd, 0,0, 0,0, 0,0,0,0,0,0,0,0] ]
      b tdsVersion71 `shouldBe` LB.concat
        [ LB.pack [0x81, 2,0]
        , LB.pack [0,0, 0x09,0x00, 0x23, 0xff,0xff,0xff,0x7f, 0x09,0x04,0xd0,0x00,0x34, 0,0, 1], "t\0"
        , LB.pack [0,0, 0x09,0x00, 0x22, 0xff,0xff,0xff,0x7f, 0,0, 2], "i\0m\0"
        , rows
        , LB.pack [0xfd, 0,0, 0,0, 0,0,0,0] ]
    it "splits a large load into packets" $ do
      let many = replicate 2000 [Just "\x01\x00\x00\x00", Just "a\x00"]
          bs = runPut (putBulkLoadMessage 512 tdsVersion74 (BulkLoad cols many))
          packet = do
            h <- getWord8
            st <- getWord8
            len <- fromIntegral <$> getWord16be
            skip (len - 4)
            if st .&. 1 == 1 then return [(h, len)] else ((h, len) :) <$> packet
          packets = runGet packet bs :: [(Word8, Int)]
      length packets `shouldSatisfy` (> 1)
      all ((== 0x07) . fst) packets `shouldBe` True
      all ((<= 512) . snd) packets `shouldBe` True

  describe "COLMETADATA" $ do
    it "decodes a column name longer than 127 characters" $ do
      let name = B.concat (replicate 130 "a\0")
          body = LB.fromStrict $ B.concat
            [ B.pack [0x81, 1,0, 0,0, 0,0, 0x38, 130], name, doneFinal ]
      case decodeEither body of
        Right (TokenStreams [TSColMetaData (Just (ColMetaData [MetaColumnData _ _ _ _ n])), TSDone _]) ->
          T.length n `shouldBe` 130
        other -> expectationFailure (show other)

  describe "ERROR" $
    it "decodes a message longer than 32767 characters" $ do
      let msgLen = 40000 :: Int
          msg = B.concat (replicate msgLen "x\0")
          le16 n = B.pack [fromIntegral n, fromIntegral (n `div` 256)]
          body = LB.fromStrict $ B.concat
            [ B.pack [0xaa, 0,0, 1,0,0,0, 1, 16], le16 msgLen, msg
            , B.pack [0, 0, 0,0], doneFinal ]
      case decodeEither body of
        Right (TokenStreams [TSError (Info _ _ _ m _ _ _), TSDone _]) -> T.length m `shouldBe` msgLen
        other -> expectationFailure (take 200 (show other))

  describe "unsupported data" $ do
    it "fails (instead of crashing) on an unsupported TYPE_INFO" $ do
      let body = LB.pack [0x81, 1,0, 0,0, 0,0, 0xf3, 1, 0x61, 0]
      case decodeEither body of
        Left _ -> return ()
        Right x -> expectationFailure (show x)

  describe "PRELOGIN" $ do
    it "round-trips the options the client sends" $ do
      let pl = Prelogin [ PLOVersion 8 0 341 0, PLOEncryption 0, PLOInstopt "MSSQLServer"
                        , PLOThreadid (Just 1000), PLOMars 0 ]
      fmap show (decodePrelogin (encode pl)) `shouldBe` Right (show pl)
    it "skips option tokens it does not know" $ do
      -- VERSION(0x00) + unknown(0x08)
      let bs = LB.pack [ 0x00,0,11,0,6, 0x08,0,17,0,1, 0xff
                       , 16,0,0,0,0,0, 7 ]
      fmap show (decodePrelogin bs) `shouldBe` Right (show (Prelogin [PLOVersion 16 0 0 0]))
    it "accepts an empty option list" $
      fmap show (decodePrelogin (LB.pack [0xff])) `shouldBe` Right (show (Prelogin []))

  describe "tinyint" $ do
    it "is unsigned (255 is not -1)" $ do
      (fromRawBytes TIInt1 (Just (LB.pack [0xff])) :: Int) `shouldBe` 255
      (fromRawBytes TIIntN1 (Just (LB.pack [0x80])) :: Int) `shouldBe` 128
    it "encodes 255 as 0xff" $
      toRawBytes TIInt1 (255 :: Int) `shouldBe` Just (LB.pack [0xff])


  describe "TDS 7.2+ token streams" $ do
    let colInt = B.pack [0x81, 1,0, 0,0,0,0, 0,0, 0x26,4, 1, 0x61,0]  -- 1 column: int (UserType ULONG)
        done74 = B.pack [0xfd, 0,0, 0xc1,0, 1,0,0,0,0,0,0,0]
        decodeV v bs = case runGetOrFail (getTokenStreamsWith v) (LB.fromStrict bs) of
          Left (_,_,e) -> Left e
          Right (_,_,x) -> Right x
    it "reads 4 byte UserType and 8 byte row count" $
      case decodeV tdsVersion74 (colInt <> B.pack [0xd1, 4, 42,0,0,0] <> done74) of
        Right (TokenStreams [TSColMetaData _, TSRow [RCDOrdinal v], TSDone (Done _ _ n)]) -> do
          (fromRawBytes (TIIntN4) v :: Int) `shouldBe` 42
          n `shouldBe` 1
        x -> expectationFailure (show x)
    it "reads NBCROW as ROW with NULL columns" $ do
      let col2 = B.pack [0x81, 2,0, 0,0,0,0, 0,0, 0x26,4, 1, 0x61,0
                                , 0,0,0,0, 0,0, 0x26,4, 1, 0x62,0]
      case decodeV tdsVersion74 (col2 <> B.pack [0xd2, 0x01, 4, 7,0,0,0] <> done74) of
        Right (TokenStreams [_, TSRow [RCDOrdinal a, RCDOrdinal b], _]) -> do
          (fromRawBytes TIIntN4 a :: Maybe Int) `shouldBe` Nothing
          (fromRawBytes TIIntN4 b :: Maybe Int) `shouldBe` Just 7
        x -> expectationFailure (show x)
    it "reads PLP values in chunks" $ do
      -- nvarchar(max)
      let colMax = B.pack [0x81, 1,0, 0,0,0,0, 0,0, 0xe7,0xff,0xff, 0x09,0x04,0xd0,0x00,0x34, 1, 0x61,0]
          plp = B.pack [0xd1, 4,0,0,0,0,0,0,0, 2,0,0,0, 0x61,0, 2,0,0,0, 0x62,0, 0,0,0,0]
          plpNull = B.pack [0xd1, 0xff,0xff,0xff,0xff,0xff,0xff,0xff,0xff]
      case decodeV tdsVersion74 (colMax <> plp <> plpNull <> done74) of
        Right (TokenStreams [TSColMetaData (Just (ColMetaData [MetaColumnData _ _ ti _ _])), TSRow [RCDOrdinal a], TSRow [RCDOrdinal b], _]) -> do
          (fromRawBytes ti a :: Maybe T.Text) `shouldBe` Just "ab"
          (fromRawBytes ti b :: Maybe T.Text) `shouldBe` Nothing
        x -> expectationFailure (show x)
    it "switches to the version in LOGINACK" $ do
      let loginAck = B.pack [0xad, 0,0, 1, 0x74,0,0,4, 0] <> B.pack [16,0,0,0]
          fixLen bs = B.take 1 bs <> B.pack [fromIntegral (B.length bs - 3), 0] <> B.drop 3 bs
      case decodeV tdsVersion71 (fixLen loginAck <> done74) of
        Right (TokenStreams [TSLoginAck _ v _ _, TSDone (Done _ _ n)]) -> (v, n) `shouldBe` (tdsVersion74, 1)
        x -> expectationFailure (show x)
    it "reads a routing ENVCHANGE" $ do
      let server = TE.encodeUtf16LE "srv.example"
          rt = runPut (do putWord8' 0; putWord16le' 11001; putWord16le' 11) <> LB.fromStrict server
          body = LB.pack [20] <> runPut (putWord16le' (fromIntegral (LB.length rt))) <> rt <> LB.pack [0,0]
          tok = LB.pack [0xe3] <> runPut (putWord16le' (fromIntegral (LB.length body))) <> body
      case decodeV tdsVersion74 (LB.toStrict tok <> done74) of
        Right (TokenStreams [TSEnvChange 20 new _, _]) -> routingInfo new `shouldBe` Just (11001, "srv.example")
        x -> expectationFailure (show x)

  describe "TDS 7.3 date and time" $ do
    it "decodes date" $
      (fromRawBytes TIDate (Just (LB.pack [0x80,0x46,0x0b])) :: Maybe Day) `shouldBe` Just (fromGregorian 2024 2 29)
    it "round-trips datetime2(7)" $ do
      let lt = LocalTime (fromGregorian 2024 2 29) (TimeOfDay 12 34 56.1234567)
      (fromRawBytes (TIDateTime2 7) (toRawBytes (TIDateTime2 7) lt) :: LocalTime) `shouldBe` lt
    it "round-trips datetimeoffset" $ do
      let zt = ZonedTime (LocalTime (fromGregorian 2024 1 1) (TimeOfDay 9 0 0)) (read "+0900")
          zt' = fromRawBytes (TIDateTimeOffset 3) (toRawBytes (TIDateTimeOffset 3) zt) :: ZonedTime
      zonedTimeToUTC zt' `shouldBe` zonedTimeToUTC zt
      show zt' `shouldBe` show zt
    it "reads datetime2 as UTCTime" $ do
      let lt = LocalTime (fromGregorian 2000 1 1) (TimeOfDay 0 0 1)
      (fromRawBytes (TIDateTime2 0) (toRawBytes (TIDateTime2 0) lt) :: UTCTime) `shouldBe` UTCTime (fromGregorian 2000 1 1) 1

  describe "sql_variant" $
    it "unwraps an int" $ do
      let (ti, rb) = unwrapVariant (TIVariant 8016) (Just (LB.pack [0x38, 0, 5,0,0,0]))
      (fromRawBytes ti rb :: Int) `shouldBe` 5

  describe "LOGIN7" $ do
    let login v fe = (defaultLogin7 { l7UserName = "sa", l7Database = "db" }) { l7TdsVersion = v, l7FeatureExt = fe } `asTypeOf` defaultLogin7
        header bs = runGet ((,,) <$> getWord32le <*> getWord32le <*> (skip 16 >> skip 3 >> getWord8)) bs
        offsetOf i bs = runGet (skip (36 + 4 * i) >> ((,) <$> getWord16le <*> getWord16le)) bs
    it "TDS 7.1: total length and offsets" $ do
      let bs = encode (login tdsVersion71 [])
      let (len, ver, _) = header bs
      (fromIntegral len, ver) `shouldBe` (LB.length bs, tdsVersion71)
      offsetOf 0 bs `shouldBe` (86, 0)
      let (o, l) = offsetOf 1 bs
      LB.take (fromIntegral l * 2) (LB.drop (fromIntegral o) bs) `shouldBe` LB.fromStrict (TE.encodeUtf16LE "sa")
    it "TDS 7.4 with FeatureExt" $ do
      let token = TE.encodeUtf16LE "tok"
          bs = encode (login tdsVersion74 [FeatureExtFedAuth (FedAuthSecurityToken token Nothing) True])
          (len, ver, flag3) = header bs
      (fromIntegral len, ver) `shouldBe` (LB.length bs, tdsVersion74)
      flag3 .&. 0x10 `shouldBe` 0x10
      offsetOf 0 bs `shouldBe` (94, 0)
      let (eo, el) = offsetOf 5 bs
      el `shouldBe` 4
      let feOff = runGet getWord32le (LB.drop (fromIntegral eo) bs)
          fe = LB.drop (fromIntegral feOff) bs
      LB.unpack (LB.take 6 fe) `shouldBe` [0x02, 11,0,0,0, 0x03]
      LB.last bs `shouldBe` 0xff

  describe "ALL_HEADERS" $
    it "puts the transaction descriptor before SQLBatch" $ do
      let bs = runPut (putClientMessage 4096 (CMSqlBatchH (transactionHeaders 0x1122) (SqlBatch "x")))
      LB.unpack (LB.take 22 (LB.drop 8 bs)) `shouldBe`
        [22,0,0,0, 18,0,0,0, 2,0, 0x22,0x11,0,0,0,0,0,0, 1,0,0,0]

  describe "table-valued parameter" $
    it "encodes the type name, the column metadata and the rows" $ do
      let ti = TIIntN4
          req = RpcRequest [RpcReqBatchProcName "p" 0
                  [RpcReqBatchTvp "@t" 0 (TvpTypeName "" "dbo" "T") [ti] [[toRawBytes ti (1 :: Int)], [Nothing]]]]
          bs = LB.unpack (encode req)
          -- after the procedure name (2 + 2) and the option flags (2)
          param = drop 6 bs
      param `shouldBe`
        ( [2, 0x40,0, 0x74,0, 0]                          -- "@t", status
       ++ [0xf3, 0, 3, 0x64,0,0x62,0,0x6f,0, 1, 0x54,0]   -- TVP_TYPE, "", "dbo", "T"
       ++ [1,0, 0,0,0,0, 1,0, 0x26,4, 0]                  -- 1 column: UserType, Flags, intn(4), no name
       ++ [0]                                             -- TVP_END_TOKEN
       ++ [1, 4, 1,0,0,0]                                 -- row: 1
       ++ [1, 0]                                          -- row: NULL
       ++ [0, 0x80] )                                     -- TVP_END_TOKEN, batch separator (7.1)

  describe "ATTENTION" $ do
    it "is a header-only packet of type 0x06" $
      LB.unpack (runPut (putClientMessage 4096 CMAttention)) `shouldBe` [0x06, 0x01, 0,8, 0,0, 0,0]
    it "reads an attention acknowledgment after the final DONE of a message" $ do
      -- DONE (final, 7.4: 8-byte row count) followed by DONE with DONE_ATTN
      let done st = LB.pack [0xfd] <> runPut (putWord16le' st >> putWord16le' 0 >> Data.Binary.Put.putWord64le 0)
          body = done 0 <> done 0x20
          msg = LB.pack [0x04, 0x01] <> runPut (Data.Binary.Put.putWord16be (fromIntegral (8 + LB.length body))) <> LB.pack [0,0,1,0] <> body
      case runGetOrFail (getServerTokenStreams tdsVersion74) msg of
        Right (_, _, TokenStreams [TSDone (Done 0 _ _), TSDone (Done 0x20 _ _)]) -> return ()
        r -> expectationFailure (show r)

  describe "incremental parsing" $ do
    it "reads a packet" $ do
      let pkt = LB.pack [0x04, 0x01, 0, 10, 0, 0, 1, 0, 0xaa, 0xbb]
      runGet getPacket pkt `shouldBe` (0x04, True, B.pack [0xaa, 0xbb])
    it "reads tokens one at a time, carrying COLMETADATA to the rows" $ do
      let colmeta = LB.pack [0x81, 1,0, 0,0,0,0, 0,0, 0x38, 1, 0x61,0]  -- one int column "a"
          row = LB.pack [0xd1, 42,0,0,0]
          done = LB.pack [0xfd, 0,0, 0,0] <> runPut (Data.Binary.Put.putWord64le 1)
          go ps bs acc
            | LB.null bs = reverse acc
            | otherwise = case runGetOrFail (getTokenStream ps) bs of
                Left (_, _, e) -> error e
                Right (rest, _, (t, ps')) -> go ps' rest (t : acc)
      case go (tokenParserState tdsVersion74) (colmeta <> row <> done) [] of
        [TSColMetaData (Just _), TSRow [RCDOrdinal _], TSDone _] -> return ()
        ts -> expectationFailure (show ts)
  where
    putWord8' = Data.Binary.Put.putWord8
    putWord16le' = Data.Binary.Put.putWord16le
