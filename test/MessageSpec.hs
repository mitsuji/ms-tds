{-# LANGUAGE OverloadedStrings #-}
module MessageSpec (spec) where

import Test.Hspec

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import Data.Binary (encode, get)
import Data.Binary.Get (runGetOrFail)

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
