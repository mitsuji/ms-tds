{-# LANGUAGE OverloadedStrings #-}
-- | The code pages of the collations, and the decoding of non-Unicode
-- strings with them.
module CodePageSpec (spec) where

import Test.Hspec

import qualified Data.ByteString as B
import Data.Word (byteSwap32)

import Database.Tds.Message (Collation (..))
import Database.Tds.Primitives.CodePage

spec :: Spec
spec = do
  describe "collationCodePage" $ do
    -- the LCID and flags (little endian on the wire) and the sort id
    let coll le sortId = Collation (byteSwap32 le) sortId
    it "uses the sort order of a SQL collation" $ do
      collationCodePage (coll 0x00d00409 52) `shouldBe` 1252  -- SQL_Latin1_General_CP1_CI_AS
      collationCodePage (coll 0x00d00409 42) `shouldBe` 850   -- SQL_Latin1_General_CP850_CI_AS
      collationCodePage (coll 0x00d00419 106) `shouldBe` 1251
    it "uses the locale of a Windows collation" $ do
      collationCodePage (coll 0x00d00411 0) `shouldBe` 932    -- Japanese_CI_AS
      collationCodePage (coll 0x00d10411 0) `shouldBe` 932    -- a variant (sort) of Japanese
      collationCodePage (coll 0x00d00804 0) `shouldBe` 936
      collationCodePage (coll 0x00d00404 0) `shouldBe` 950
      collationCodePage (coll 0x00d00c1a 0) `shouldBe` 1251   -- Serbian (Cyrillic)
      collationCodePage (coll 0x00d0081a 0) `shouldBe` 1250   -- Serbian (Latin)
      collationCodePage (coll 0x00d00439 0) `shouldBe` 1252   -- Hindi (Unicode only)
    it "uses UTF-8 with the UTF-8 flag" $
      collationCodePage (coll 0x04d00409 0) `shouldBe` 65001

  describe "decodeCodePage" $ do
    it "decodes Shift_JIS (CP932)" $
      decodeCodePage 932 (B.pack [0x93, 0xfa, 0x96, 0x7b, 0x8c, 0xea]) `shouldBe` Just "日本語"
    it "decodes UTF-8" $
      decodeCodePage 65001 "\xe6\x97\xa5" `shouldBe` Just "日"
    it "decodes ASCII in any code page" $
      decodeCodePage 932 "abc" `shouldBe` Just "abc"
    it "keeps the last character of CP1255" $
      decodeCodePage 1255 (B.pack [0xf9, 0xec, 0xe5, 0xed]) `shouldBe` Just "שלום"
    it "decodes CP1258" $
      decodeCodePage 1258 (B.pack [0xd0, 0xf4, 0x6e, 0x67, 0x80]) `shouldBe` Just "Đông€"
    it "replaces invalid bytes" $
      decodeCodePage 932 (B.pack [0x41, 0x82]) `shouldBe` Just "A\xfffd"
