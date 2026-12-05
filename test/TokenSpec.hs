{-# LANGUAGE OverloadedStrings #-}
-- | Token streams of the server (TDS 7.1) and the packets of messages.
module TokenSpec (spec, le16, le32, bVarChar, usVarChar, doneFinal, decodeTokens) where

import Test.Hspec
import Test.QuickCheck

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Binary (get, put)
import Data.Binary.Get (runGetOrFail)
import Data.Binary.Put (runPut)
import Data.Int (Int32, Int64)
import Data.Word (Word8)

import Database.Tds.Message

import DataStreamSpec (col, typeInfos, rawBytesFor, encodeRaw)


le16 :: Integral a => a -> [Word8]
le16 n = [fromIntegral n, fromIntegral (fromIntegral n `div` (256 :: Integer))]

le32 :: Integral a => a -> [Word8]
le32 n = [ fromIntegral (fromIntegral n `div` (256 ^ k) :: Integer) | k <- [0 .. 3 :: Int] ]

utf16 :: T.Text -> [Word8]
utf16 = B.unpack . T.encodeUtf16LE

-- | B_VARCHAR: length in UTF-16 code units (1 byte) and UTF-16LE
bVarChar :: T.Text -> [Word8]
bVarChar t = fromIntegral (length (utf16 t) `div` 2) : utf16 t

-- | US_VARCHAR: length in UTF-16 code units (2 bytes) and UTF-16LE
usVarChar :: T.Text -> [Word8]
usVarChar t = le16 (length (utf16 t) `div` 2) <> utf16 t

-- | A token with a 2 byte length
withLength :: Word8 -> [Word8] -> [Word8]
withLength token body = token : le16 (length body) <> body

doneFinal :: [Word8]
doneFinal = [0xfd, 0, 0, 0, 0, 0, 0, 0, 0]

decodeTokens :: [Word8] -> Either String [TokenStream]
decodeTokens bs = case runGetOrFail get (LB.pack bs) of
  Left (_, _, e) -> Left e
  Right (_, _, TokenStreams ts) -> Right ts

-- | Decode and compare with 'show' (the token types have no Eq).
infix 1 `shouldDecodeTo`
shouldDecodeTo :: [Word8] -> [TokenStream] -> Expectation
shouldDecodeTo bs ts = fmap (map show) (decodeTokens bs) `shouldBe` Right (map show ts)

shouldFailToDecode :: [Word8] -> Expectation
shouldFailToDecode bs = decodeTokens bs `shouldSatisfy` either (const True) (const False)

isLarge :: TypeInfo -> Bool
isLarge ti = case ti of
  TIText _ _ -> True
  TINText _ _ -> True
  TIImage _ -> True
  _ -> False

-- | COLMETADATA of one nullable column "c" of the type.
colMetaData :: TypeInfo -> [Word8]
colMetaData ti = [0x81] <> le16 (1 :: Int) <> le16 (0 :: Int) <> le16 (0x0009 :: Int)
              <> LB.unpack (runPut (put ti)) <> tableName <> bVarChar "c"
  where
    tableName = if isLarge ti then usVarChar "dbo.t" else []

packet :: Word8 -> Word8 -> [Word8] -> [Word8]
packet t status body = [t, status] <> be16 (length body + 8) <> [0, 0, 1, 0] <> body
  where be16 n = [fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]


spec :: Spec
spec = do
  describe "DONE, DONEINPROC, DONEPROC" $ do
    it "reads the status, the current command and the row count" $
      [0xfd] <> le16 (0x0010 :: Int) <> le16 (0xc1 :: Int) <> le32 (42 :: Int)
        `shouldDecodeTo` [TSDone (Done 0x10 0xc1 42)]
    it "reads tokens until a DONE without the more bit (0x0001)" $
      ([0xff] <> le16 (0x0011 :: Int) <> le16 (0xc1 :: Int) <> le32 (1 :: Int)
       <> [0xfe] <> le16 (0x0001 :: Int) <> le16 (0 :: Int) <> le32 (0 :: Int)
       <> [0xfd] <> le16 (0 :: Int) <> le16 (0 :: Int) <> le32 (0 :: Int)
       <> doneFinal) -- not read
        `shouldDecodeTo` [TSDoneInProc (Done 0x11 0xc1 1), TSDoneProc (Done 1 0 0), TSDone (Done 0 0 0)]
    it "ends with DONEINPROC or DONEPROC without the more bit as well" $ do
      ([0xff] <> le16 (0 :: Int) <> le16 (0 :: Int) <> le32 (3 :: Int)) `shouldDecodeTo` [TSDoneInProc (Done 0 0 3)]
      ([0xfe] <> le16 (0 :: Int) <> le16 (0 :: Int) <> le32 (0 :: Int)) `shouldDecodeTo` [TSDoneProc (Done 0 0 0)]

  describe "ENVCHANGE" $ do
    it "reads a database change (new value first, in characters)" $
      withLength 0xe3 ([1] <> bVarChar "db2" <> bVarChar "master") <> doneFinal
        `shouldDecodeTo` [TSEnvChange 1 (T.encodeUtf16LE "db2") (T.encodeUtf16LE "master"), TSDone (Done 0 0 0)]
    it "reads a packet size change" $
      withLength 0xe3 ([4] <> bVarChar "8192" <> bVarChar "4096") <> doneFinal
        `shouldDecodeTo` [TSEnvChange 4 (T.encodeUtf16LE "8192") (T.encodeUtf16LE "4096"), TSDone (Done 0 0 0)]
    it "reads a SQL collation (in bytes)" $
      withLength 0xe3 [7, 5, 0x09, 0x04, 0xd0, 0x00, 0x34, 0] <> doneFinal
        `shouldDecodeTo` [TSEnvChange 7 (B.pack [0x09, 0x04, 0xd0, 0x00, 0x34]) "", TSDone (Done 0 0 0)]

  describe "ERROR and INFO" $ do
    let body = le32 (8134 :: Int) <> [1, 16] <> usVarChar "Divide by zero error encountered."
               <> bVarChar "server1" <> bVarChar "proc1" <> le16 (7 :: Int)
        info = Info 8134 1 16 "Divide by zero error encountered." "server1" "proc1" 7
    it "reads ERROR" $ withLength 0xaa body <> doneFinal `shouldDecodeTo` [TSError info, TSDone (Done 0 0 0)]
    it "reads INFO" $ withLength 0xab body <> doneFinal `shouldDecodeTo` [TSInfo info, TSDone (Done 0 0 0)]
    it "reads Unicode text" $
      withLength 0xab (le32 (0 :: Int) <> [1, 0] <> usVarChar "こんにちは \x1F600" <> bVarChar "" <> bVarChar "" <> le16 (1 :: Int)) <> doneFinal
        `shouldDecodeTo` [TSInfo (Info 0 1 0 "こんにちは \x1F600" "" "" 1), TSDone (Done 0 0 0)]

  describe "LOGINACK" $
    it "reads the interface, the TDS version, the program name and version" $
      withLength 0xad ([1, 0x71, 0x00, 0x00, 0x01] <> bVarChar "Microsoft SQL Server\0\0" <> [16, 0, 0x0f, 0xa0]) <> doneFinal
        `shouldDecodeTo` [TSLoginAck 1 0x71000001 "Microsoft SQL Server" 0x10000fa0, TSDone (Done 0 0 0)]

  describe "RETURNSTATUS and RETURNVALUE" $ do
    it "reads a negative return status" $
      ([0x79] <> le32 (-5 :: Int32) <> doneFinal) `shouldDecodeTo` [TSReturnStatus (-5), TSDone (Done 0 0 0)]
    it "reads an output parameter" $
      ([0xac] <> le16 (1 :: Int) <> bVarChar "@out" <> [0x01] <> le16 (0 :: Int) <> le16 (0x0009 :: Int)
       <> [0x26, 4, 4] <> le32 (1234 :: Int) <> doneFinal)
        `shouldDecodeTo` [TSReturnValue (ReturnValue 1 "@out" 1 0 9 TIIntN4 (Just (LB.pack (le32 (1234 :: Int))))), TSDone (Done 0 0 0)]
    it "reads a NULL output parameter" $
      ([0xac] <> le16 (0 :: Int) <> bVarChar "@s" <> [0x01] <> le16 (0 :: Int) <> le16 (0 :: Int)
       <> [0xe7] <> le16 (100 :: Int) <> [0x09, 0x04, 0xd0, 0x00, 0x34] <> [0xff, 0xff] <> doneFinal)
        `shouldDecodeTo` [TSReturnValue (ReturnValue 0 "@s" 1 0 0 (TINVarChar 100 col) Nothing), TSDone (Done 0 0 0)]

  describe "ORDER, COLINFO, TABNAME, OFFSET, SSPI" $ do
    it "reads ORDER" $ withLength 0xa9 (le16 (1 :: Int) <> le16 (3 :: Int)) <> doneFinal
      `shouldDecodeTo` [TSOrder [1, 3], TSDone (Done 0 0 0)]
    it "reads COLINFO with and without a different column name" $
      withLength 0xa5 ([1, 1, 0] <> [2, 1, 0x20] <> bVarChar "base") <> doneFinal
        `shouldDecodeTo` [TSColInfo [ColProperty 1 1 0 Nothing, ColProperty 2 1 0x20 (Just "base")], TSDone (Done 0 0 0)]
    it "reads TABNAME with multi-part names" $
      withLength 0xa4 ([2] <> usVarChar "dbo" <> usVarChar "t1" <> [1] <> usVarChar "t2") <> doneFinal
        `shouldDecodeTo` [TSTabName [["dbo", "t1"], ["t2"]], TSDone (Done 0 0 0)]
    it "reads OFFSET" $ ([0x78] <> le16 (0x0161 :: Int) <> le16 (7 :: Int) <> doneFinal)
      `shouldDecodeTo` [TSOffset (Offset 0x161 7), TSDone (Done 0 0 0)]
    it "reads SSPI" $ withLength 0xed [1, 2, 3] <> doneFinal
      `shouldDecodeTo` [TSSSPI (B.pack [1, 2, 3]), TSDone (Done 0 0 0)]

  describe "COLMETADATA and ROW" $ do
    it "reads a column and a row of every type" $
      forAll (elements (filter (not . isLarge) (map fst typeInfos))) $ \ti -> forAll (rawBytesFor ti) $ \rb ->
        colMetaData ti <> [0xd1] <> LB.unpack (encodeRaw ti rb) <> doneFinal
          `shouldDecodeTo` [ TSColMetaData (Just (ColMetaData [MetaColumnData 0 9 ti Nothing "c"]))
                           , TSRow [RCDOrdinal rb], TSDone (Done 0 0 0) ]
    it "reads text, ntext and image with the table name, the text pointer and the timestamp" $
      mapM_ (\ti -> do
               let ptr = B.replicate 16 0xab
                   value = "abcd"
               colMetaData ti <> [0xd1, 16] <> B.unpack ptr <> [1, 0, 0, 0, 0, 0, 0, 0] <> le32 (4 :: Int) <> LB.unpack value
                 <> [0xd1, 0] <> doneFinal
                 `shouldDecodeTo` [ TSColMetaData (Just (ColMetaData [MetaColumnData 0 9 ti (Just "dbo.t") "c"]))
                                  , TSRow [RCDLarge (Just ptr) (Just 1) (Just value)]
                                  , TSRow [RCDLarge Nothing Nothing Nothing], TSDone (Done 0 0 0) ])
        [TIText 0x7fffffff col, TINText 0x7ffffffe col, TIImage 0x7fffffff]
    it "reads several columns and rows" $
      ([0x81] <> le16 (2 :: Int)
       <> le16 (0 :: Int) <> le16 (0 :: Int) <> [0x38] <> bVarChar "id"
       <> le16 (0 :: Int) <> le16 (1 :: Int) <> [0xe7] <> le16 (20 :: Int) <> [0x09, 0x04, 0xd0, 0x00, 0x34] <> bVarChar "name"
       <> [0xd1] <> le32 (1 :: Int) <> le16 (2 :: Int) <> utf16 "a"
       <> [0xd1] <> le32 (2 :: Int) <> [0xff, 0xff]
       <> [0xfd] <> le16 (0x10 :: Int) <> le16 (0xc1 :: Int) <> le32 (2 :: Int))
        `shouldDecodeTo` [ TSColMetaData (Just (ColMetaData [MetaColumnData 0 0 TIInt4 Nothing "id", MetaColumnData 0 1 (TINVarChar 20 col) Nothing "name"]))
                         , TSRow [RCDOrdinal (Just (LB.pack (le32 (1 :: Int)))), RCDOrdinal (Just (LB.pack (utf16 "a")))]
                         , TSRow [RCDOrdinal (Just (LB.pack (le32 (2 :: Int)))), RCDOrdinal Nothing]
                         , TSDone (Done 0x10 0xc1 2) ]
    it "uses the latest COLMETADATA for the rows" $
      (colMetaData TIInt4 <> [0xd1] <> le32 (1 :: Int) <> colMetaData TIInt2 <> [0xd1] <> le16 (2 :: Int) <> doneFinal)
        `shouldDecodeTo` [ TSColMetaData (Just (ColMetaData [MetaColumnData 0 9 TIInt4 Nothing "c"])), TSRow [RCDOrdinal (Just (LB.pack (le32 (1 :: Int))))]
                         , TSColMetaData (Just (ColMetaData [MetaColumnData 0 9 TIInt2 Nothing "c"])), TSRow [RCDOrdinal (Just (LB.pack (le16 (2 :: Int))))]
                         , TSDone (Done 0 0 0) ]
    it "reads COLMETADATA without columns (0xffff)" $
      ([0x81, 0xff, 0xff] <> doneFinal) `shouldDecodeTo` [TSColMetaData Nothing, TSDone (Done 0 0 0)]
    it "fails on a ROW without COLMETADATA" $ shouldFailToDecode ([0xd1] <> le32 (1 :: Int) <> doneFinal)

  describe "unsupported tokens" $
    it "fail instead of crashing" $
      mapM_ (\t -> shouldFailToDecode ([t, 0, 0, 0, 0] <> doneFinal)) [0x88, 0xd3, 0xae, 0xee, 0xd2, 0xe4, 0x01, 0x02]

  describe "messages" $ do
    it "reads a server message split into several packets" $ do
      let body = withLength 0xab (le32 (1 :: Int) <> [1, 0] <> usVarChar "hello" <> bVarChar "" <> bVarChar "" <> le16 (1 :: Int)) <> doneFinal
          (a, b) = splitAt 10 body
      fmap show (runGetOrFail getServerMessage (LB.pack (packet 0x04 0 a <> packet 0x04 1 b)) >>= \(_, _, TokenStreams ts) -> return ts)
        `shouldBe` Right (show [TSInfo (Info 1 1 0 "hello" "" "" 1), TSDone (Done 0 0 0)])
    it "rejects a server message that is not a TABULAR RESULT (0x04)" $
      (runGetOrFail getServerMessage (LB.pack (packet 0x01 1 doneFinal)) :: Either (LB.ByteString, Int64, String) (LB.ByteString, Int64, TokenStreams))
        `shouldSatisfy` either (const True) (const False)
    it "splits a client message into packets of the packet size" $ do
      let sql = T.replicate 1000 "x"
          bs = LB.unpack $ runPut $ putClientMessage 512 (CMSqlBatch (SqlBatch sql))
          packets = splitPackets bs
      map (\(t, s, l, _) -> (t, s, l)) packets `shouldBe` replicate 3 (0x01, 0, 512) <> [(0x01, 1, 2000 - 3 * 504 + 8)]
      concatMap (\(_, _, _, b) -> b) packets `shouldBe` utf16 sql
    it "sends a short message in one packet" $
      LB.unpack (runPut (putClientMessage 4096 (CMSqlBatch (SqlBatch "SELECT 1"))))
        `shouldBe` [0x01, 0x01, 0, 24, 0, 0, 0, 0] <> utf16 "SELECT 1"
    it "encodes PRELOGIN as packet type 0x12" $
      take 2 (LB.unpack (runPut (putClientMessage 4096 (CMPrelogin (Prelogin [PLOEncryption 0]))))) `shouldBe` [0x12, 0x01]

  describe "RPC request" $ do
    it "encodes a request by procedure ID with parameters" $
      LB.unpack (runPut (putClientMessage 4096 (CMRpcRequest (RpcRequest
        [RpcReqBatchProcId 10 0 [ RpcReqBatchParam "@p" 0 TIIntN4 (Just (LB.pack (le32 (1 :: Int))))
                                , RpcReqBatchParam "" 1 (TINVarChar 8 col) Nothing ]]))))
        `shouldBe` packet' 0x03 ([0xff, 0xff, 10, 0, 0, 0]
                                 <> bVarChar "@p" <> [0, 0x26, 4, 4] <> le32 (1 :: Int)
                                 <> [0, 1, 0xe7, 8, 0, 0x09, 0x04, 0xd0, 0x00, 0x34, 0xff, 0xff]
                                 <> [0x80])
    it "encodes a request by procedure name (length in UTF-16 code units)" $
      LB.unpack (runPut (putClientMessage 4096 (CMRpcRequest (RpcRequest [RpcReqBatchProcName "sp_\x1F600" 2 []]))))
        `shouldBe` packet' 0x03 (usVarChar "sp_\x1F600" <> [2, 0, 0x80])
  where
    packet' t body = packet0 t body
    packet0 t body = [t, 1] <> [fromIntegral ((length body + 8) `div` 256), fromIntegral ((length body + 8) `mod` 256)] <> [0, 0, 0, 0] <> body


splitPackets :: [Word8] -> [(Word8, Word8, Int, [Word8])]
splitPackets [] = []
splitPackets bs =
  let len = fromIntegral (bs !! 2) * 256 + fromIntegral (bs !! 3)
      (p, rest) = splitAt len bs
  in (head p, p !! 1, len, drop 8 p) : splitPackets rest
