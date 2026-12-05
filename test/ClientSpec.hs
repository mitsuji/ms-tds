{-# LANGUAGE OverloadedStrings #-}
-- | LOGIN7, PRELOGIN and the decimal types of the client.
module ClientSpec (spec) where

import Test.Hspec
import Test.QuickCheck

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Binary (encode, get)
import Data.Binary.Get (runGet, runGetOrFail, getWord8, getWord16le, getWord32le, getWord32be, getInt32le, skip)
import Data.Bits (shiftL, shiftR, xor, (.|.))
import Data.Fixed (resolution)
import Data.Word (Word8, Word16)

import Database.Tds.Message
import Database.Tds.Primitives.Fixed


login :: Login7
login = defaultLogin7 { l7ClientHostName = "host", l7UserName = "sa", l7Password = "pass"
                      , l7AppName = "app", l7ServerName = "server", l7CltIntName = "lib"
                      , l7Language = "us_english", l7Database = "db"
                      , l7PacketSize = 8192, l7ClientPID = 1234, l7TimeZone = -540, l7Collation = 0x09040000 }

-- | The offset and the length (in characters) of the i-th variable field.
offsetOf :: Int -> LB.ByteString -> (Word16, Word16)
offsetOf i bs = runGet (skip (36 + 4 * i + (if i >= 9 then 6 else 0)) >> ((,) <$> getWord16le <*> getWord16le)) bs

field :: Int -> LB.ByteString -> B.ByteString
field i bs = let (o, l) = offsetOf i bs in LB.toStrict (LB.take (fromIntegral l * 2) (LB.drop (fromIntegral o) bs))

utf16 :: T.Text -> B.ByteString
utf16 = T.encodeUtf16LE

-- [MS-TDS] 2.2.6.4: swap the nibbles, then XOR 0xA5
obfuscate :: B.ByteString -> B.ByteString
obfuscate = B.map (\w -> ((w `shiftL` 4) .|. (w `shiftR` 4)) `xor` 0xa5)

decodePrelogin :: LB.ByteString -> Either String Prelogin
decodePrelogin bs = case runGetOrFail get bs of
  Left (_, _, e) -> Left e
  Right (_, _, x) -> Right x

roundTripPrelogin :: Prelogin -> Either String String
roundTripPrelogin p = show <$> decodePrelogin (encode p)


spec :: Spec
spec = do
  describe "LOGIN7" $ do
    let bs = encode login
    it "starts with the total length and the fixed fields" $ do
      runGet getWord32le bs `shouldBe` fromIntegral (LB.length bs)
      runGet (skip 4 >> ((,,,) <$> getWord32le <*> getWord32le <*> getWord32le <*> getWord32le)) bs
        `shouldBe` (tdsVersion, 8192, 0, 1234)
      runGet (skip 24 >> ((,,,,,) <$> getWord8 <*> getWord8 <*> getWord8 <*> getWord8 <*> getInt32le <*> getWord32be)) bs
        `shouldBe` (0xe0, 0, 0, 0, -540, 0x09040000)
    it "places the variable fields after the 86 byte header" $ do
      offsetOf 0 bs `shouldBe` (86, 4)
      map (\i -> field i bs) [0, 1, 3, 4, 6, 7, 8]
        `shouldBe` map utf16 ["host", "sa", "app", "server", "lib", "us_english", "db"]
      offsetOf 5 bs `shouldBe` (fst (offsetOf 4 bs) + 12, 0) -- unused
    it "obfuscates the password" $ do
      field 2 bs `shouldBe` obfuscate (utf16 "pass")
      obfuscate (utf16 "a") `shouldBe` B.pack [0xb3, 0xa5]
    it "pads the client MAC address to 6 bytes" $ do
      let bs' = encode login { l7ClientMacAddr = mempty }
      runGet getWord32le bs' `shouldBe` fromIntegral (LB.length bs')
      field 1 bs' `shouldBe` utf16 "sa"
      LB.take 6 (LB.drop 72 (encode login { l7ClientMacAddr = B.pack [1, 2, 3, 4, 5, 6] })) `shouldBe` LB.pack [1, 2, 3, 4, 5, 6]
    it "keeps the offsets consistent for any field values" $
      property $ \(h, u, p, d) -> do
        let l = defaultLogin7 { l7ClientHostName = T.pack h, l7UserName = T.pack u, l7Password = T.pack p, l7Database = T.pack d }
            bs' = encode l
        runGet getWord32le bs' `shouldBe` fromIntegral (LB.length bs')
        (field 0 bs', field 1 bs', field 2 bs', field 8 bs')
          `shouldBe` (utf16 (T.pack h), utf16 (T.pack u), obfuscate (utf16 (T.pack p)), utf16 (T.pack d))

  describe "PRELOGIN" $ do
    it "encodes the option table and the payload" $
      LB.unpack (encode (Prelogin [PLOVersion 8 0 341 0, PLOEncryption 1]))
        `shouldBe` [ 0x00, 0, 11, 0, 6,  0x01, 0, 17, 0, 1,  0xff
                   , 8, 0, 0x01, 0x55, 0, 0,  1 ]
    it "round-trips every option" $ do
      let p = Prelogin [ PLOVersion 16 0 1000 0, PLOEncryption 2, PLOInstopt "MSSQLServer"
                       , PLOThreadid (Just 77), PLOMars 1
                       , PLOTraceid (B.replicate 16 1) (B.replicate 16 2) 3
                       , PLOFedAuthRequired 1, PLONonceOpt (B.replicate 32 9) ]
      roundTripPrelogin p `shouldBe` Right (show p)
    it "round-trips an empty instance name and THREADID without a value" $ do
      let p = Prelogin [PLOInstopt "", PLOThreadid Nothing, PLOMars 0]
      roundTripPrelogin p `shouldBe` Right (show p)
    it "reads a response of SQL Server" $
      -- VERSION 16.0.1000.6, ENCRYPTION_OFF, INSTOPT "", THREADID (none), MARS 0, FEDAUTHREQUIRED 0
      decodePrelogin (LB.pack [ 0x00, 0, 31, 0, 6,  0x01, 0, 37, 0, 1,  0x02, 0, 38, 0, 1
                              , 0x03, 0, 39, 0, 0,  0x04, 0, 39, 0, 1,  0x06, 0, 40, 0, 1, 0xff
                              , 16, 0, 0x03, 0xe8, 0, 6,  0,  0,  0,  0 ])
        `shouldSatisfy` (\r -> fmap show r == Right (show (Prelogin [ PLOVersion 16 0 1000 6, PLOEncryption 0, PLOInstopt ""
                                                                    , PLOThreadid Nothing, PLOMars 0, PLOFedAuthRequired 0 ])))
    it "rejects an option offset inside the option table" $
      decodePrelogin (LB.pack [0x01, 0, 0, 0, 1, 0xff, 0]) `shouldSatisfy` either (const True) (const False)

  describe "Fixed" $
    it "has the resolutions 10^0 .. 10^38" $
      ( [ resolution (0 :: Fixed0)
      , resolution (0 :: Fixed1)
      , resolution (0 :: Fixed2)
      , resolution (0 :: Fixed3)
      , resolution (0 :: Fixed4)
      , resolution (0 :: Fixed5)
      , resolution (0 :: Fixed6)
      , resolution (0 :: Fixed7)
      , resolution (0 :: Fixed8)
      , resolution (0 :: Fixed9)
      , resolution (0 :: Fixed10)
      , resolution (0 :: Fixed11)
      , resolution (0 :: Fixed12)
      , resolution (0 :: Fixed13)
      , resolution (0 :: Fixed14)
      , resolution (0 :: Fixed15)
      , resolution (0 :: Fixed16)
      , resolution (0 :: Fixed17)
      , resolution (0 :: Fixed18)
      , resolution (0 :: Fixed19)
      , resolution (0 :: Fixed20)
      , resolution (0 :: Fixed21)
      , resolution (0 :: Fixed22)
      , resolution (0 :: Fixed23)
      , resolution (0 :: Fixed24)
      , resolution (0 :: Fixed25)
      , resolution (0 :: Fixed26)
      , resolution (0 :: Fixed27)
      , resolution (0 :: Fixed28)
      , resolution (0 :: Fixed29)
      , resolution (0 :: Fixed30)
      , resolution (0 :: Fixed31)
      , resolution (0 :: Fixed32)
      , resolution (0 :: Fixed33)
      , resolution (0 :: Fixed34)
      , resolution (0 :: Fixed35)
      , resolution (0 :: Fixed36)
      , resolution (0 :: Fixed37)
      , resolution (0 :: Fixed38)
      ] :: [Integer]) `shouldBe` [10 ^ k | k <- [0 .. 38 :: Int]]
