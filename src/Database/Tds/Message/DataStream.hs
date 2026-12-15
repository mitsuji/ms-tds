{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_HADDOCK hide #-}
{-# LANGUAGE FlexibleInstances #-}
-- Stream Types:    https://msdn.microsoft.com/en-us/library/dd303435.aspx
-- Data Types:      https://msdn.microsoft.com/en-us/library/dd305325.aspx
-- Data Stream:     https://msdn.microsoft.com/en-us/library/dd340794.aspx


module Database.Tds.Message.DataStream ( TypeInfo (..)
                                       , RawBytes (..)
                                       , getRawBytes
                                       , putRawBytes
                                       , Data (..)
                                       , XmlSchema
                                       , isPLP
                                       , unwrapVariant
                                       ) where

import Data.Monoid((<>))
import Control.Applicative((<$>),(<*>))

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Unsafe as B (unsafeIndex)
import Data.Bits (shiftL, (.|.))

import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as LT

import Data.Word (Word8(..),Word16(..),Word32(..),Word64(..))
import Data.Int (Int8(..),Int16(..),Int32(..),Int64(..))

import Data.Binary (Put(..),Get(..),Binary(..))
import qualified Data.Binary.Put as Put
import qualified Data.Binary.Get as Get

import Data.Time (UTCTime(..),Day,TimeOfDay,LocalTime(..),ZonedTime(..),localTimeToUTC,utcToLocalTime,utc,zonedTimeToUTC,utcToZonedTime)
import Data.UUID.Types (UUID)
import qualified Data.UUID.Types as UUID

import Data.Fixed(Fixed(..),HasResolution(..))

import Database.Tds.Primitives.Null
import Database.Tds.Primitives.Money
import Database.Tds.Primitives.DateTime
import Database.Tds.Primitives.Float
import Database.Tds.Primitives.Decimal
import Database.Tds.Primitives.Collation
import Database.Tds.Primitives.CodePage (collationCodePage, decodeCodePage)

import Data.Maybe (fromJust)
import Control.Exception (SomeException, ErrorCall(..), try, evaluate, fromException)
import System.IO.Unsafe (unsafeDupablePerformIO)




-- | [\[MS-TDS\] 2.2.5.4 Data Type Definitions](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/ffb02215-af07-4b50-8545-1fd522106c68)
data TypeInfo = TINull       -- 0x1f
              | TIBit        -- 0x32
              | TIInt1       -- 0x30
              | TIInt2       -- 0x34
              | TIInt4       -- 0x38
              | TIInt8       -- 0x7f
              | TIMoney4     -- 0x7a
              | TIMoney8     -- 0x3c
              | TIDateTime4  -- 0x3a
              | TIDateTime8  -- 0x3d
              | TIFlt4       -- 0x3b
              | TIFlt8       -- 0x3e
                
              | TIBitN        -- 0x68
              | TIIntN1       -- 0x26
              | TIIntN2       -- 0x26
              | TIIntN4       -- 0x26
              | TIIntN8       -- 0x26
              | TIMoneyN4     -- 0x6e
              | TIMoneyN8     -- 0x6e
              | TIDateTimeN4  -- 0x6f
              | TIDateTimeN8  -- 0x6f
              | TIFltN4       -- 0x6d
              | TIFltN8       -- 0x6d
                
              | TIGUID                     -- 0x24
              | TIDecimalN !Precision !Scale -- 0x6a, 0x37(legacy)
              | TINumericN !Precision !Scale -- 0x6c, 0x3f(legacy)
                
              | TIChar !Word8                  -- 0x2f(legacy) -- [TODO] test
              | TIVarChar !Word8               -- 0x27(legacy) -- [TODO] test
              | TIBigChar !Word16 !Collation    -- 0xaf
              | TIBigVarChar !Word16 !Collation -- 0xa7
              | TIText !Word32 !Collation       -- 0x23
                
              | TINChar !Word16 !Collation    -- 0xef
              | TINVarChar !Word16 !Collation -- 0xe7
              | TINText !Word32 !Collation    -- 0x63
                
              | TIBinary !Word8        -- 0x2d(legacy) -- [TODO] test
              | TIVarBinary !Word8     -- 0x25(legacy) -- [TODO] test
              | TIBigBinary !Word16    -- 0xad
              | TIBigVarBinary !Word16 -- 0xa5
              | TIImage !Word32        -- 0x22

              -- TDS 7.2
              | TIXml !(Maybe XmlSchema) -- 0xf1 (always PLP)
              | TIUdt !Word16 !T.Text !T.Text !T.Text !T.Text -- 0xf0: max length, db name, schema name, type name, assembly qualified name (always PLP)
              | TIVariant !Word32        -- 0x62 sql_variant

              -- TDS 7.3
              | TIDate                   -- 0x28
              | TITime !Scale            -- 0x29
              | TIDateTime2 !Scale       -- 0x2a
              | TIDateTimeOffset !Scale  -- 0x2b
              deriving (Show)

-- | XML schema collection of an xml column: database name, owning schema, collection name.
type XmlSchema = (T.Text, T.Text, T.Text)

-- | Partially Length-Prefixed: the @(max)@ types, xml and UDT.
isPLP :: TypeInfo -> Bool
isPLP (TIBigVarChar 0xffff _) = True
isPLP (TINVarChar 0xffff _) = True
isPLP (TIBigVarBinary 0xffff) = True
isPLP (TIXml _) = True
isPLP (TIUdt{}) = True
isPLP _ = False


-- https://msdn.microsoft.com/en-us/library/dd358284.aspx
-- https://msdn.microsoft.com/en-us/library/dd305325.aspx
getTypeInfo :: Get TypeInfo
getTypeInfo = f =<< Get.getWord8
  where
    f :: Word8 -> Get TypeInfo
    f 0x1f = return TINull
    f 0x32 = return TIBit
    f 0x30 = return TIInt1
    f 0x34 = return TIInt2
    f 0x38 = return TIInt4
    f 0x7f = return TIInt8
    f 0x7a = return TIMoney4
    f 0x3c = return TIMoney8
    f 0x3a = return TIDateTime4
    f 0x3d = return TIDateTime8
    f 0x3b = return TIFlt4
    f 0x3e = return TIFlt8

    f 0x68 = do
      _ <- Get.getWord8
      return TIBitN

    f 0x26 = do
      len <- Get.getWord8
      case len of
        1 -> return TIIntN1
        2 -> return TIIntN2
        4 -> return TIIntN4
        8 -> return TIIntN8
        _ -> fail "getTypeInfo: invalid data length"

    f 0x6e = do
      len <- Get.getWord8
      case len of
        4 -> return TIMoneyN4
        8 -> return TIMoneyN8
        _ -> fail "getTypeInfo: invalid data length"

    f 0x6f = do
      len <- Get.getWord8
      case len of
        4 -> return TIDateTimeN4
        8 -> return TIDateTimeN8
        _ -> fail "getTypeInfo: invalid data length"
  
    f 0x6d = do
      len <- Get.getWord8
      case len of
        4 -> return TIFltN4
        8 -> return TIFltN8
        _ -> fail "getTypeInfo: invalid data length"
  
    f 0x24 = do
      len <- Get.getWord8 -- 0x10 (16byte)
      case len of
        16 -> return TIGUID
        _ -> fail "getTypeInfo: invalid data length"
  
    f 0x37 = f 0x6a
    f 0x6a = do
      _ <- Get.getWord8
      TIDecimalN <$> Get.getWord8 -- precision
                 <*> Get.getWord8 -- scale

    f 0x3f = f 0x6c
    f 0x6c = do
      _ <- Get.getWord8
      TINumericN <$> Get.getWord8 -- precision
                 <*> Get.getWord8 -- scale

    -- [TODO] test
    -- [MEMO] no collation
    f 0x2f = TIChar <$> Get.getWord8

    -- [TODO] test
    -- [MEMO] no collation
    f 0x27 = TIVarChar <$> Get.getWord8

    f 0xaf = TIBigChar <$> Get.getWord16le
                       <*> getCollation -- collation

    f 0xa7 = TIBigVarChar <$> Get.getWord16le
                          <*> getCollation -- collation

    f 0x23 = TIText <$> Get.getWord32le
                    <*> getCollation -- collation

    f 0xef = TINChar <$> Get.getWord16le
                     <*> getCollation -- collation

    f 0xe7 = TINVarChar <$> Get.getWord16le
                        <*> getCollation -- collation

    f 0x63 = TINText <$> Get.getWord32le
                     <*> getCollation -- collation

    -- [TODO] test
    f 0x2d = TIBinary <$> Get.getWord8

    -- [TODO] test
    f 0x25 = TIVarBinary <$> Get.getWord8

    f 0xad = TIBigBinary <$> Get.getWord16le

    f 0xa5 = TIBigVarBinary <$> Get.getWord16le

    f 0x22 = TIImage <$> Get.getWord32le

    f 0xf1 = do
      present <- Get.getWord8
      if present == 0
        then return $ TIXml Nothing
        else do db <- getBVarChar
                owner <- getBVarChar
                coll <- getUSVarChar
                return $ TIXml $ Just (db, owner, coll)

    f 0xf0 = TIUdt <$> Get.getWord16le <*> getBVarChar <*> getBVarChar <*> getBVarChar <*> getUSVarChar

    f 0x62 = TIVariant <$> Get.getWord32le

    f 0x28 = return TIDate
    f 0x29 = TITime <$> Get.getWord8
    f 0x2a = TIDateTime2 <$> Get.getWord8
    f 0x2b = TIDateTimeOffset <$> Get.getWord8

    f x = fail $ "getTypeInfo: unsupported data type 0x" <> showHex2 x

    showHex2 :: Word8 -> String
    showHex2 w = [hexDigit (w `div` 16), hexDigit (w `mod` 16)]
    hexDigit d = "0123456789abcdef" !! fromIntegral d



-- https://msdn.microsoft.com/en-us/library/dd358284.aspx
-- https://msdn.microsoft.com/en-us/library/dd305325.aspx
putTypeInfo :: TypeInfo -> Put
putTypeInfo (TINull     ) = Put.putWord8 0x1f -- [TODO] test
putTypeInfo (TIBit      ) = Put.putWord8 0x32
putTypeInfo (TIInt1     ) = Put.putWord8 0x30
putTypeInfo (TIInt2     ) = Put.putWord8 0x34
putTypeInfo (TIInt4     ) = Put.putWord8 0x38
putTypeInfo (TIInt8     ) = Put.putWord8 0x7f
putTypeInfo (TIMoney4   ) = Put.putWord8 0x7a
putTypeInfo (TIMoney8   ) = Put.putWord8 0x3c
putTypeInfo (TIDateTime4) = Put.putWord8 0x3a
putTypeInfo (TIDateTime8) = Put.putWord8 0x3d
putTypeInfo (TIFlt4     ) = Put.putWord8 0x3b
putTypeInfo (TIFlt8     ) = Put.putWord8 0x3e

putTypeInfo (TIBitN      ) = Put.putWord8 0x68 >> Put.putWord8 1
putTypeInfo (TIIntN1     ) = Put.putWord8 0x26 >> Put.putWord8 1
putTypeInfo (TIIntN2     ) = Put.putWord8 0x26 >> Put.putWord8 2
putTypeInfo (TIIntN4     ) = Put.putWord8 0x26 >> Put.putWord8 4
putTypeInfo (TIIntN8     ) = Put.putWord8 0x26 >> Put.putWord8 8
putTypeInfo (TIMoneyN4   ) = Put.putWord8 0x6e >> Put.putWord8 4
putTypeInfo (TIMoneyN8   ) = Put.putWord8 0x6e >> Put.putWord8 8
putTypeInfo (TIDateTimeN4) = Put.putWord8 0x6f >> Put.putWord8 4
putTypeInfo (TIDateTimeN8) = Put.putWord8 0x6f >> Put.putWord8 8
putTypeInfo (TIFltN4     ) = Put.putWord8 0x6d >> Put.putWord8 4
putTypeInfo (TIFltN8     ) = Put.putWord8 0x6d >> Put.putWord8 8

putTypeInfo (TIGUID) = Put.putWord8 0x24 >> Put.putWord8 16
putTypeInfo (TIDecimalN p s) = do
  Put.putWord8 0x6a
  Put.putWord8 $ (precisionToLen p) +1
  Put.putWord8 p
  Put.putWord8 s
putTypeInfo (TINumericN p s) = do
  Put.putWord8 0x6c
  Put.putWord8 $ (precisionToLen p) +1
  Put.putWord8 p
  Put.putWord8 s


putTypeInfo (TIChar len) = do -- [TODO] test
  Put.putWord8 0x2f
  Put.putWord8 len
  -- [MEMO] no collation

putTypeInfo (TIVarChar len) = do -- [TODO] test
  Put.putWord8 0x27
  Put.putWord8 len
  -- [MEMO] no collation
  
putTypeInfo (TIBigChar len col) = do
  Put.putWord8 0xaf
  Put.putWord16le len
  putCollation col
  
putTypeInfo (TIBigVarChar len col) = do
  Put.putWord8 0xa7
  Put.putWord16le len
  putCollation col

putTypeInfo (TIText len col) = do
  Put.putWord8 0x23
  Put.putWord32le len
  putCollation col


putTypeInfo (TINChar len col) = do
  Put.putWord8 0xef
  Put.putWord16le len
  putCollation col
  
putTypeInfo (TINVarChar len col) = do
  Put.putWord8 0xe7
  Put.putWord16le len
  putCollation col

putTypeInfo (TINText len col) = do
  Put.putWord8 0x63
  Put.putWord32le len
  putCollation col


putTypeInfo (TIBinary len) = do -- [TODO] test
  Put.putWord8 0x2d
  Put.putWord8 len

putTypeInfo (TIVarBinary len) = do -- [TODO] test
  Put.putWord8 0x25
  Put.putWord8 len
  
putTypeInfo (TIBigBinary len) = do
  Put.putWord8 0xad
  Put.putWord16le len
  
putTypeInfo (TIBigVarBinary len) = do
  Put.putWord8 0xa5
  Put.putWord16le len

putTypeInfo (TIImage len) = do
  Put.putWord8 0x22
  Put.putWord32le len

putTypeInfo (TIXml Nothing) = Put.putWord8 0xf1 >> Put.putWord8 0
putTypeInfo (TIXml (Just (db,owner,coll))) = do
  Put.putWord8 0xf1
  Put.putWord8 1
  putBVarChar db
  putBVarChar owner
  putUSVarChar coll

putTypeInfo (TIUdt len db schema name aqn) = do
  Put.putWord8 0xf0
  Put.putWord16le len
  putBVarChar db
  putBVarChar schema
  putBVarChar name
  putUSVarChar aqn

putTypeInfo (TIVariant len) = Put.putWord8 0x62 >> Put.putWord32le len

putTypeInfo TIDate = Put.putWord8 0x28
putTypeInfo (TITime s) = Put.putWord8 0x29 >> Put.putWord8 s
putTypeInfo (TIDateTime2 s) = Put.putWord8 0x2a >> Put.putWord8 s
putTypeInfo (TIDateTimeOffset s) = Put.putWord8 0x2b >> Put.putWord8 s


getBVarChar :: Get T.Text
getBVarChar = Get.getWord8 >>= \len -> T.decodeUtf16LE <$> Get.getByteString ((fromIntegral len :: Int) * 2)

getUSVarChar :: Get T.Text
getUSVarChar = Get.getWord16le >>= \len -> T.decodeUtf16LE <$> Get.getByteString ((fromIntegral len :: Int) * 2)

putBVarChar :: T.Text -> Put
putBVarChar t = do
  let bs = T.encodeUtf16LE t
  Put.putWord8 $ fromIntegral $ B.length bs `div` 2
  Put.putByteString bs

putUSVarChar :: T.Text -> Put
putUSVarChar t = do
  let bs = T.encodeUtf16LE t
  Put.putWord16le $ fromIntegral $ B.length bs `div` 2
  Put.putByteString bs

  
instance Binary TypeInfo where
  put = putTypeInfo
  get = getTypeInfo




type RawBytes = Maybe B.ByteString

getRawBytes :: TypeInfo -> Get RawBytes
getRawBytes ti | isPLP ti = getPLP
getRawBytes ti = f ti
  where
    -- a slice of the input (not a copy)
    bytes :: Int -> Get B.ByteString
    bytes = Get.getByteString

    get8n :: Get RawBytes
    get8n = do
      len <- Get.getWord8
      if len == 0
        then return Nothing
        else Just <$> (bytes $ fromIntegral len)
    
    get8s :: Get RawBytes
    get8s = do
      len <- Get.getWord8
      if len == 0xff
        then return Nothing
        else Just <$> (bytes $ fromIntegral len)
    
    get16s :: Get RawBytes
    get16s = do
      len <- Get.getWord16le
      if len == 0xffff
        then return Nothing
        else Just <$> (bytes $ fromIntegral len)
    
    get32s :: Get RawBytes
    get32s = do
      len <- Get.getWord32le
      if len == 0xffffffff
        then return Nothing
        else Just <$> (bytes $ fromIntegral len)

    f :: TypeInfo -> Get RawBytes
    f TINull      = return Nothing
    f TIBit       = Just <$> bytes 1
    f TIInt1      = Just <$> bytes 1
    f TIInt2      = Just <$> bytes 2
    f TIInt4      = Just <$> bytes 4
    f TIInt8      = Just <$> bytes 8
    f TIMoney4    = Just <$> bytes 4
    f TIMoney8    = Just <$> bytes 8
    f TIDateTime4 = Just <$> bytes 4
    f TIDateTime8 = Just <$> bytes 8
    f TIFlt4      = Just <$> bytes 4
    f TIFlt8      = Just <$> bytes 8

    f TIBitN  = get8n
    f TIIntN1 = get8n
    f TIIntN2 = get8n
    f TIIntN4 = get8n
    f TIIntN8 = get8n
    f TIMoneyN4 = get8n
    f TIMoneyN8 = get8n
    f TIDateTimeN4 = get8n
    f TIDateTimeN8 = get8n
    f TIFltN4 = get8n
    f TIFltN8 = get8n
    
    f TIGUID = get8n
      
    f (TIDecimalN _ _) = get8n
    f (TINumericN _ _) = get8n

    f (TIChar _) = get8s
    f (TIVarChar _) = get8s
    f (TIBigChar _ _) = get16s
    f (TIBigVarChar _ _) = get16s
    f (TIText _ _) = get32s

    f (TINChar _ _) = get16s
    f (TINVarChar _ _) = get16s
    f (TINText _ _) = get32s
             
    f (TIBinary _) = get8s
    f (TIVarBinary _) = get8s
    f (TIBigBinary _) = get16s
    f (TIBigVarBinary _) = get16s
    f (TIImage _) = get32s

    f (TIVariant _) = do
      len <- Get.getWord32le
      if len == 0
        then return Nothing
        else Just <$> (bytes $ fromIntegral len)

    f TIDate = get8n
    f (TITime _) = get8n
    f (TIDateTime2 _) = get8n
    f (TIDateTimeOffset _) = get8n

    f x = fail $ "getRawBytes: unexpected type " <> show x


-- | [\[MS-TDS\] 2.2.5.2.3 Partially Length-prefixed Bytes](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/3f983fde-0509-485a-8c40-a9fa6679a828)
getPLP :: Get RawBytes
getPLP = do
  total <- Get.getWord64le
  if total == 0xffffffffffffffff
    then return Nothing
    else Just . B.concat <$> chunks
  where
    chunks = do
      len <- Get.getWord32le
      if len == 0
        then return []
        else (:) <$> Get.getByteString (fromIntegral len) <*> chunks

putPLP :: RawBytes -> Put
putPLP Nothing = Put.putWord64le 0xffffffffffffffff
putPLP (Just bs) = do
  Put.putWord64le $ fromIntegral $ B.length bs
  chunk bs
  Put.putWord32le 0
  where
    chunk c | B.null c = return ()
            | otherwise = Put.putWord32le (fromIntegral $ B.length c) >> Put.putByteString c


putRawBytes :: TypeInfo -> RawBytes -> Put
putRawBytes ti rb | isPLP ti = putPLP rb
putRawBytes ti rb = g ti rb
  where

    put8n :: RawBytes -> Put
    put8n Nothing = Put.putWord8 0
    put8n (Just bs) = do
      Put.putWord8 $ fromIntegral $ B.length bs
      Put.putByteString bs
    
    put8s :: RawBytes -> Put
    put8s Nothing = Put.putWord8 0xff
    put8s (Just bs) = do
      Put.putWord8 $ fromIntegral $ B.length bs
      Put.putByteString bs
    
    put16s :: RawBytes -> Put
    put16s Nothing = Put.putWord16le 0xffff
    put16s (Just bs) = do
      Put.putWord16le $ fromIntegral $ B.length bs
      Put.putByteString bs
    
    put32s :: RawBytes -> Put
    put32s Nothing = Put.putWord32le 0xffffffff
    put32s (Just bs) = do
      Put.putWord32le $ fromIntegral $ B.length bs
      Put.putByteString bs
    

    g :: TypeInfo -> RawBytes -> Put
    g TINull _ = return ()
    
    g TIBit Nothing        = error "putRawBytes: Nothing is not convertible to TIBit"
    g TIInt1 Nothing       = error "putRawBytes: Nothing is not convertible to TIInt1"
    g TIInt2 Nothing       = error "putRawBytes: Nothing is not convertible to TIInt2"
    g TIInt4 Nothing       = error "putRawBytes: Nothing is not convertible to TIInt4"
    g TIInt8 Nothing       = error "putRawBytes: Nothing is not convertible to TIInt8"
    g TIMoney4 Nothing     = error "putRawBytes: Nothing is not convertible to TIMoney4"
    g TIMoney8 Nothing     = error "putRawBytes: Nothing is not convertible to TIMoney8"
    g TIDateTime4 Nothing  = error "putRawBytes: Nothing is not convertible to TIDateTime4"
    g TIDateTime8 Nothing  = error "putRawBytes: Nothing is not convertible to TIDateTime8"
    g TIFlt4 Nothing       = error "putRawBytes: Nothing is not convertible to TIFlt4"
    g TIFlt8 Nothing       = error "putRawBytes: Nothing is not convertible to TIFlt8"
    
    g TIBit (Just bs)       = Put.putByteString bs
    g TIInt1 (Just bs)      = Put.putByteString bs
    g TIInt2 (Just bs)      = Put.putByteString bs
    g TIInt4 (Just bs)      = Put.putByteString bs
    g TIInt8 (Just bs)      = Put.putByteString bs
    g TIMoney4 (Just bs)    = Put.putByteString bs
    g TIMoney8 (Just bs)    = Put.putByteString bs
    g TIDateTime4 (Just bs) = Put.putByteString bs
    g TIDateTime8 (Just bs) = Put.putByteString bs
    g TIFlt4 (Just bs)      = Put.putByteString bs
    g TIFlt8 (Just bs)      = Put.putByteString bs

    g TIBitN rb       = put8n rb
    g TIIntN1 rb      = put8n rb
    g TIIntN2 rb      = put8n rb
    g TIIntN4 rb      = put8n rb
    g TIIntN8 rb      = put8n rb
    g TIMoneyN4 rb    = put8n rb
    g TIMoneyN8 rb    = put8n rb
    g TIDateTimeN4 rb = put8n rb
    g TIDateTimeN8 rb = put8n rb
    g TIFltN4 rb      = put8n rb
    g TIFltN8 rb      = put8n rb
    
    g TIGUID rb = put8n rb

    g (TIDecimalN _ _) rb = put8n rb
    g (TINumericN _ _) rb = put8n rb

    g (TIChar _) rb = put8s rb
    g (TIVarChar _) rb = put8s rb
    g (TIBigChar _ _) rb = put16s rb
    g (TIBigVarChar _ _) rb = put16s rb
    g (TIText _ _) rb = put32s rb

    g (TINChar _ _) rb = put16s rb
    g (TINVarChar _ _) rb = put16s rb
    g (TINText _ _) rb = put32s rb

    g (TIBinary _) rb = put8s rb
    g (TIVarBinary _) rb = put8s rb
    g (TIBigBinary _) rb = put16s rb
    g (TIBigVarBinary _) rb = put16s rb
    g (TIImage _) rb = put32s rb

    g (TIVariant _) Nothing = Put.putWord32le 0
    g (TIVariant _) (Just bs) = Put.putWord32le (fromIntegral $ B.length bs) >> Put.putByteString bs

    g TIDate rb = put8n rb
    g (TITime _) rb = put8n rb
    g (TIDateTime2 _) rb = put8n rb
    g (TIDateTimeOffset _) rb = put8n rb

    g x _ = error $ "putRawBytes: unexpected type " <> show x



  
withValidNull :: TypeInfo -> (TypeInfo -> a) -> a
withValidNull = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@TINull g = g ti
    f ti _ = error $ "withValidNull: " <> (show ti) <> " is not convertible from/to Null"



withValidIntegral :: String -> TypeInfo -> (TypeInfo -> a) -> a
withValidIntegral tn = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@TIBit g = g ti
    f ti@TIInt1 g = g ti
    f ti@TIInt2 g = g ti
    f ti@TIInt4 g = g ti
    f ti@TIInt8 g = g ti
    f ti@TIBitN g = g ti
    f ti@TIIntN1 g = g ti
    f ti@TIIntN2 g = g ti 
    f ti@TIIntN4 g = g ti
    f ti@TIIntN8 g = g ti
    f ti@TINull g = g ti -- NULL (e.g. a NULL sql_variant) is convertible to Maybe a
    f ti _ = error $ "withValidIntegral: " <> (show ti) <> " is not convertible from/to " <> tn

withValidBool = withValidIntegral "Bool"
withValidInt = withValidIntegral "Int"
withValidInteger = withValidIntegral "Integer"

isIntegralN :: TypeInfo -> Bool
isIntegralN = f
  where
    f :: TypeInfo -> Bool
    f TIBitN = True
    f TIIntN1 = True
    f TIIntN2 = True
    f TIIntN4 = True
    f TIIntN8 = True
    f _ = False


getIntegral :: Integral a => TypeInfo -> Get a
getIntegral TIBit  = fromIntegral <$> Get.getWord8
getIntegral TIInt1 = fromIntegral <$> Get.getWord8 -- tinyint is unsigned (0 - 255)
getIntegral TIInt2 = fromIntegral <$> Get.getInt16le
getIntegral TIInt4 = fromIntegral <$> Get.getInt32le
getIntegral TIInt8 = fromIntegral <$> Get.getInt64le
getIntegral TIBitN  = getIntegral TIBit
getIntegral TIIntN1 = getIntegral TIInt1
getIntegral TIIntN2 = getIntegral TIInt2
getIntegral TIIntN4 = getIntegral TIInt4
getIntegral TIIntN8 = getIntegral TIInt8


putIntegral :: Integral a => TypeInfo -> a -> Put
putIntegral TIBit  i = Put.putWord8 $ fromIntegral i
putIntegral TIInt1 i = Put.putWord8 $ inRange "tinyint" 0 255 i
putIntegral TIInt2 i = Put.putInt16le $ inRange "smallint" (-32768) 32767 i
putIntegral TIInt4 i = Put.putInt32le $ inRange "int" (-2147483648) 2147483647 i
putIntegral TIInt8 i = Put.putInt64le $ inRange "bigint" (-9223372036854775808) 9223372036854775807 i
putIntegral TIBitN  i = putIntegral TIBit i
putIntegral TIIntN1 i = putIntegral TIInt1 i
putIntegral TIIntN2 i = putIntegral TIInt2 i
putIntegral TIIntN4 i = putIntegral TIInt4 i
putIntegral TIIntN8 i = putIntegral TIInt8 i

-- | A value that fits the SQL type, instead of silently wrapping it.
inRange :: (Integral a, Num b) => String -> Integer -> Integer -> a -> b
inRange name lo hi i
  | n < lo || n > hi = error $ "putIntegral: " <> show n <> " is out of the range of " <> name
  | otherwise = fromInteger n
  where n = toInteger i



  
withValidMoney :: TypeInfo -> (TypeInfo -> a) -> a
withValidMoney  = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@TIMoney4 g = g ti
    f ti@TIMoney8 g = g ti
    f ti@TIMoneyN4 g = g ti
    f ti@TIMoneyN8 g = g ti
    f ti@TINull g = g ti -- NULL (e.g. a NULL sql_variant) is convertible to Maybe a
    f ti _ = error $ "withValidMoney: " <> (show ti) <> " is not convertible from/to Money"

isMoneyN :: TypeInfo -> Bool
isMoneyN = f
  where
    f :: TypeInfo -> Bool
    f TIMoneyN4 = True
    f TIMoneyN8 = True
    f _ = False
    
getMoney :: TypeInfo -> Get Money
getMoney TIMoney4 = bytesToMoney4 <$> Get.getInt32le
getMoney TIMoney8 = bytesToMoney8 <$> Get.getInt32le <*> Get.getInt32le
getMoney TIMoneyN4 = getMoney TIMoney4
getMoney TIMoneyN8 = getMoney TIMoney8

putMoney :: TypeInfo -> Money -> Put
putMoney TIMoney4 f = Put.putInt32le $ moneyToBytes4 f
putMoney TIMoney8 f = do
  let (m,l) = moneyToBytes8 f
  Put.putInt32le m
  Put.putInt32le l
putMoney TIMoneyN4 f = putMoney TIMoney4 f
putMoney TIMoneyN8 f = putMoney TIMoney8 f


  

withValidUTCTime :: TypeInfo -> (TypeInfo -> a) -> a
withValidUTCTime  = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@TIDateTime4 g = g ti
    f ti@TIDateTime8 g = g ti
    f ti@TIDateTimeN4 g = g ti
    f ti@TIDateTimeN8 g = g ti
    f ti@(TIDateTime2 _) g = g ti
    f ti@(TIDateTimeOffset _) g = g ti
    f ti@TINull g = g ti -- NULL (e.g. a NULL sql_variant) is convertible to Maybe a
    f ti _ = error $ "withValidUTCTime: " <> (show ti) <> " is not convertible from/to UTCTime"

isUTCTimeN :: TypeInfo -> Bool
isUTCTimeN = f
  where
    f :: TypeInfo -> Bool
    f TIDateTimeN4 = True
    f TIDateTimeN8 = True
    f (TIDateTime2 _) = True
    f (TIDateTimeOffset _) = True
    f _ = False
    
getUTCTime :: TypeInfo -> Get UTCTime
getUTCTime TIDateTime4 = bytesToUtc4 <$> Get.getWord16le <*> Get.getWord16le
getUTCTime TIDateTime8 = bytesToUtc8 <$> Get.getInt32le <*> Get.getWord32le
getUTCTime TIDateTimeN4 = getUTCTime TIDateTime4
getUTCTime TIDateTimeN8 = getUTCTime TIDateTime8
getUTCTime (TIDateTime2 s) = localTimeToUTC utc <$> getDateTime2 s
getUTCTime (TIDateTimeOffset s) = zonedTimeToUTC <$> getDateTimeOffset s

putUTCTime :: TypeInfo -> UTCTime -> Put
putUTCTime TIDateTime4 time = do
  let (wday,wmin) = utcToBytes4 time
  Put.putWord16le wday
  Put.putWord16le wmin
putUTCTime TIDateTime8 time = do
  let (iday,w3hsec) = utcToBytes8 time
  Put.putInt32le iday
  Put.putWord32le w3hsec
putUTCTime TIDateTimeN4 time = putUTCTime TIDateTime4 time
putUTCTime TIDateTimeN8 time = putUTCTime TIDateTime8 time
putUTCTime (TIDateTime2 s) time = putDateTime2 s $ utcToLocalTime utc time
putUTCTime (TIDateTimeOffset s) time = putDateTimeOffset s $ utcToZonedTime utc time




withValidFloat' :: String -> TypeInfo -> (TypeInfo -> a) -> a
withValidFloat' tn = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@TIFlt4 g = g ti
    f ti@TIFlt8 g = g ti
    f ti@TIFltN4 g = g ti
    f ti@TIFltN8 g = g ti
    f ti@TINull g = g ti -- NULL (e.g. a NULL sql_variant) is convertible to Maybe a
    f ti _ = error $ "withValidFloat': " <> (show ti) <> " is not convertible from/to " <> tn

withValidFloat = withValidFloat' "Float"
withValidDouble = withValidFloat' "Double"

isFloatN :: TypeInfo -> Bool
isFloatN = f
  where
    f :: TypeInfo -> Bool
    f TIFltN4 = True
    f TIFltN8 = True
    f _ = False
    
getFloat :: Fractional a => TypeInfo -> Get a
getFloat TIFlt4 = realToFrac . wordToFloat <$> Get.getWord32le
getFloat TIFlt8 = realToFrac . wordToDouble <$> Get.getWord64le
getFloat TIFltN4 = getFloat TIFlt4
getFloat TIFltN8 = getFloat TIFlt8

putFloat :: Real a => TypeInfo -> a -> Put
putFloat TIFlt4 f = Put.putWord32le $ floatToWord $ realToFrac f
putFloat TIFlt8 f = Put.putWord64le $ doubleToWord $ realToFrac f
putFloat TIFltN4 f = putFloat TIFlt4 f
putFloat TIFltN8 f = putFloat TIFlt8 f








withValidFixed :: TypeInfo -> (TypeInfo -> a) -> a
withValidFixed  = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@(TIDecimalN _ _) g = g ti
    f ti@(TINumericN _ _) g = g ti
    f ti@TINull g = g ti -- NULL (e.g. a NULL sql_variant) is convertible to Maybe a
    f ti _ = error $ "withValidFixed: " <> (show ti) <> " is not convertible from/to Fixed"

-- https://msdn.microsoft.com/en-us/library/ee780893.aspx
-- [MEMO] sign byte + signed bytes
getFixed :: (HasResolution a) => Int -> Get (Fixed a)
getFixed len =
  bytesToFixed <$> Get.getWord8 <*> (Get.getByteString $ fromIntegral $ len -1)

putFixed :: (HasResolution a) => TypeInfo -> Fixed a -> Put
putFixed (TIDecimalN p _) f = do -- [TODO] test
  let (s,bs) = fixedToBytes p f
  Put.putWord8 s
  Put.putByteString bs
putFixed (TINumericN p s) f = putFixed (TIDecimalN p s) f




withValidUUID :: TypeInfo -> (TypeInfo -> a) -> a
withValidUUID  = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@TIGUID g = g ti
    f ti@TINull g = g ti -- NULL (e.g. a NULL sql_variant) is convertible to Maybe a
    f ti _ = error $ "withValidUUID: " <> (show ti) <> " is not convertible from/to UUID"

getUUID :: TypeInfo -> Get (Maybe UUID)
getUUID _ = do
  (d1,d2,d3,d4) <- (,,,) <$> Get.getWord32le <*> Get.getWord16le <*> Get.getWord16le <*> Get.getByteString 8
  return $ UUID.fromByteString $ LB.fromStrict $
    runPut $ Put.putWord32be d1 >> Put.putWord16be d2 >> Put.putWord16be d3 >> Put.putByteString d4

putUUID :: TypeInfo -> UUID -> Put
putUUID _ x = do
  let bs = UUID.toByteString x
  let (d1,d2,d3,d4) = flip runGet (LB.toStrict bs) $ (,,,) <$> Get.getWord32be <*> Get.getWord16be <*> Get.getWord16be <*> Get.getByteString 8
  Put.putWord32le d1 >> Put.putWord16le d2 >> Put.putWord16le d3 >> Put.putByteString d4




withValidByteString :: TypeInfo -> (TypeInfo -> a) -> a
withValidByteString  = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@(TIChar _) g = g ti
    f ti@(TIVarChar _) g = g ti
    f ti@(TIBigChar _ _) g = g ti
    f ti@(TIBigVarChar _ _) g = g ti
    f ti@(TIText _ _) g = g ti
    f ti@(TIBinary _) g = g ti
    f ti@(TIVarBinary _) g = g ti
    f ti@(TIBigBinary _) g = g ti
    f ti@(TIBigVarBinary _) g = g ti
    f ti@(TIImage _) g = g ti
    f ti@(TIUdt{}) g = g ti
    f ti@TINull g = g ti -- NULL (e.g. a NULL sql_variant) is convertible to Maybe a
    f ti _ = error $ "withValidByteString: " <> (show ti) <> " is not convertible from/to ByteString"
    



withValidText' :: String -> TypeInfo -> (TypeInfo -> a) -> a
withValidText' tn = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@(TINChar _ _) g = g ti
    f ti@(TINVarChar _ _) g = g ti
    f ti@(TINText _ _) g = g ti
    f ti@(TIXml _) g = g ti
    f ti@TINull g = g ti -- NULL (e.g. a NULL sql_variant) is convertible to Maybe a
    f ti _ = error $ "withValidText: " <> (show ti) <> " is not convertible from/to " <> tn

withValidText = withValidText' "Text"
withValidString = withValidText' "String"

-- | The types read as text: also the non-Unicode ones of a collation
-- (@char@, @varchar@, @text@), decoded with its code page.
withValidTextFrom' :: String -> TypeInfo -> (TypeInfo -> a) -> a
withValidTextFrom' tn = f
  where
    f :: TypeInfo -> (TypeInfo -> a) -> a
    f ti@(TIBigChar _ _) g = g ti
    f ti@(TIBigVarChar _ _) g = g ti
    f ti@(TIText _ _) g = g ti
    f ti g = withValidText' tn ti g

withValidTextFrom = withValidTextFrom' "Text"
withValidStringFrom = withValidTextFrom' "String"

-- | The text of a value of a text type: UTF-16 for the Unicode types, the
-- code page of the collation for the others.
decodeText :: TypeInfo -> B.ByteString -> T.Text
decodeText ti bs = case ti of
  TIBigChar _ c -> codePage c
  TIBigVarChar _ c -> codePage c
  TIText _ c -> codePage c
  _ -> T.decodeUtf16LE bs
  where
    codePage c = let cp = collationCodePage c
                 in case decodeCodePage cp bs of
                      Just t -> t
                      Nothing -> error $ "Text.fromRawBytes: code page " <> show cp <> " is not available"

decodeLazyText :: TypeInfo -> B.ByteString -> LT.Text
decodeLazyText ti bs = LT.fromStrict (decodeText ti bs)



runGet :: Get a -> B.ByteString -> a
runGet f bs = Get.runGet f (LB.fromStrict bs)

runPut :: Put -> B.ByteString
runPut f = LB.toStrict (Put.runPut f)


runGetBool :: TypeInfo -> B.ByteString -> Bool
runGetBool ti bs = (/=0) $ runGet (getIntegral ti) bs

runPutBool :: TypeInfo -> Bool -> B.ByteString
runPutBool ti b = runPut $ putIntegral ti $ if b then 1 else 0



-- [TODO] check nullable flag

-- | [\[MS-TDS\] 2.2.5.5.1 System Data Type Values](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/5773bd3e-a8cf-45cc-a058-3fd3ec3a8aff)
class Data a where
  fromRawBytes :: TypeInfo -> RawBytes -> a
  toRawBytes :: TypeInfo -> a -> RawBytes

  -- | 'fromRawBytes' that returns the reason instead of throwing it, when
  -- the value is not convertible (a type that does not match, NULL, a
  -- value out of the range of the type ...).
  fromRawBytesEither :: TypeInfo -> RawBytes -> Either String a
  fromRawBytesEither = catchFromRawBytes

-- | 'fromRawBytes' with its exceptions caught: the default of
-- 'fromRawBytesEither'.
catchFromRawBytes :: Data a => TypeInfo -> RawBytes -> Either String a
catchFromRawBytes ti rb = unsafeDupablePerformIO $ do
  r <- try (evaluate (fromRawBytes ti rb))
  return $ case r of
    Right x -> Right x
    Left (e :: SomeException) -> Left $ case fromException e of
      Just (ErrorCallWithLocation m _) -> m
      Nothing -> show e
{-# NOINLINE catchFromRawBytes #-}

-- | Whether a type is one of the integer types (also @bit@).
isIntegralType :: TypeInfo -> Bool
isIntegralType ti = case ti of
  TIBit -> True; TIInt1 -> True; TIInt2 -> True; TIInt4 -> True; TIInt8 -> True
  TIBitN -> True; TIIntN1 -> True; TIIntN2 -> True; TIIntN4 -> True; TIIntN8 -> True
  _ -> False

-- | The width of an integer type, 0 for the others.
integralWidth :: TypeInfo -> Int
integralWidth t = case t of
  TIBit -> 1; TIInt1 -> 1; TIInt2 -> 2; TIInt4 -> 4; TIInt8 -> 8
  TIBitN -> 1; TIIntN1 -> 1; TIIntN2 -> 2; TIIntN4 -> 4; TIIntN8 -> 8
  _ -> 0

-- | 'fromRawBytesEither' of an integer type, without catching exceptions
-- when the value has the width of its type.
integralEither :: (Data a, Integral a) => TypeInfo -> RawBytes -> Either String a
integralEither ti rb@(Just bs)
  | w /= 0 && B.length bs == w = Right $! integralFromBytes ti bs
  where w = integralWidth ti
integralEither ti rb = catchFromRawBytes ti rb

-- | Whether UTF-16LE bytes are valid (even length, surrogates in pairs), so
-- that 'T.decodeUtf16LE' does not throw.
validUtf16LE :: B.ByteString -> Bool
validUtf16LE bs = even n && go 0
  where
    n = B.length bs
    hi i = B.unsafeIndex bs (i + 1)
    go !i | i >= n = True
          | h < 0xd8 || h > 0xdf = go (i + 2)
          | h <= 0xdb = i + 3 < n && (let l = hi (i + 2) in l >= 0xdc && l <= 0xdf) && go (i + 4)
          | otherwise = False
      where h = hi i


instance Data Null where
  fromRawBytes ti rb = withValidNull ti $ \_ -> f rb
    where
      f Nothing = Null
      f _ = error "Null.fromRawBytes: non-Null value is not convertible to Null"
  toRawBytes ti _ = withValidNull ti $ \_ -> Nothing

instance Data Bool where
  fromRawBytes ti (Just bs) = withValidBool ti $ \vt -> runGetBool vt bs
  fromRawBytes ti Nothing = withValidBool ti $ \_ -> error "Bool.fromRawBytes: Null value is not convertible to Bool"
  toRawBytes ti b = withValidBool ti $ \vt -> Just $ runPutBool vt b
  fromRawBytesEither ti rb = (/= (0 :: Int)) <$> integralEither ti rb

-- | An integer of its bytes, read directly (no 'Get') when the length is the
-- one of the type: rows hold many of them.
integralFromBytes :: Integral a => TypeInfo -> B.ByteString -> a
integralFromBytes vt bs = case (width vt, B.length bs) of
  (1, 1) -> fromIntegral (B.unsafeIndex bs 0)                      -- bit, tinyint (unsigned)
  (2, 2) -> fromIntegral (fromIntegral (le 2) :: Int16)
  (4, 4) -> fromIntegral (fromIntegral (le 4) :: Int32)
  (8, 8) -> fromIntegral (fromIntegral (le 8) :: Int64)
  _ -> runGet (getIntegral vt) bs
  where
    le :: Int -> Word64
    le n = go (n - 1) 0
      where go i !acc | i < 0 = acc
                      | otherwise = go (i - 1) (acc `shiftL` 8 .|. fromIntegral (B.unsafeIndex bs i))
    width :: TypeInfo -> Int
    width t = case t of
      TIBit -> 1; TIInt1 -> 1; TIInt2 -> 2; TIInt4 -> 4; TIInt8 -> 8
      TIBitN -> 1; TIIntN1 -> 1; TIIntN2 -> 2; TIIntN4 -> 4; TIIntN8 -> 8
      _ -> 0

instance Data Int where
  fromRawBytes ti (Just bs) = withValidInt ti $ \vt -> integralFromBytes vt bs
  fromRawBytes ti Nothing = withValidInt ti $ \_ -> error "Int.fromRawBytes: Null value is not convertible to Int"
  toRawBytes ti i = withValidInt ti $ \vt -> Just $ runPut $ putIntegral vt i
  fromRawBytesEither = integralEither

instance Data Integer where
  fromRawBytes ti (Just bs) = withValidInteger ti $ \vt -> integralFromBytes vt bs
  fromRawBytes ti Nothing = withValidInteger ti $ \_ -> error "Integer.fromRawBytes: Null value is not convertible to Integer"
  toRawBytes ti i = withValidInteger ti $ \vt -> Just $ runPut $ putIntegral vt i
  fromRawBytesEither = integralEither

instance Data Money where
  fromRawBytes ti (Just bs) = withValidMoney ti $ \vt -> runGet (getMoney vt) bs
  fromRawBytes ti Nothing = withValidMoney ti $ \_-> error "Money.fromRawBytes: Null value is not convertible to Money"
  toRawBytes ti m = withValidMoney ti $ \vt -> Just $ runPut $ putMoney vt m
    
instance Data UTCTime where
  fromRawBytes ti (Just bs) = withValidUTCTime ti $ \vt -> runGet (getUTCTime vt) bs
  fromRawBytes ti Nothing = withValidUTCTime ti $ \_ -> error "UTCTime.fromRawBytes: Null value is not convertible to UTCTime"
  toRawBytes ti dt = withValidUTCTime ti $ \vt -> Just $ runPut $ putUTCTime vt dt

instance Data Float where
  fromRawBytes ti (Just bs) = withValidFloat ti $ \vt -> runGet (getFloat vt) bs
  fromRawBytes ti Nothing = withValidFloat ti $ \_ -> error "Float.fromRawBytes: Null value is not convertible to Float"
  toRawBytes ti f = withValidFloat ti $ \vt -> Just $ runPut $ putFloat vt f
  fromRawBytesEither = floatEither

instance Data Double where
  fromRawBytes ti (Just bs) = withValidDouble ti $ \vt -> runGet (getFloat vt) bs
  fromRawBytes ti Nothing = withValidDouble ti $ \_ -> error "Double.fromRawBytes: Null value is not convertible to Double"
  toRawBytes ti f = withValidDouble ti $ \vt -> Just $ runPut $ putFloat vt f
  fromRawBytesEither = floatEither


-- | 'fromRawBytesEither' of a floating point type, without catching
-- exceptions when the value has the width of its type.
floatEither :: (Data a, Fractional a) => TypeInfo -> RawBytes -> Either String a
floatEither ti rb@(Just bs) = case (ti, B.length bs) of
  (TIFlt4, 4) -> ok; (TIFltN4, 4) -> ok; (TIFlt8, 8) -> ok; (TIFltN8, 8) -> ok
  _ -> catchFromRawBytes ti rb
  where ok = Right $! runGet (getFloat ti) bs
floatEither ti rb = catchFromRawBytes ti rb

instance (HasResolution a) => Data (Fixed a) where
  fromRawBytes ti (Just bs) = withValidFixed ti $ \_ ->
    runGet (getFixed (fromIntegral $ B.length bs)) bs
  fromRawBytes ti Nothing = withValidFixed ti $ \_ -> error "Fixed.fromRawBytes: Null value is not convertible to Fixed"
  toRawBytes ti f = withValidFixed ti $ \vt -> Just $ runPut $ putFixed vt f
    
instance Data UUID where
  fromRawBytes ti (Just bs) = withValidUUID ti $ \vt -> case runGet (getUUID vt) bs of
                                                          Nothing -> error "UUID.fromRawBytes: UUID.fromBtyteString error"
                                                          Just (uuid) -> uuid
  fromRawBytes ti Nothing = withValidUUID ti $ \_ -> error "UUID.fromRawBytes: Null value is not convertible to UUID"
  toRawBytes ti uuid = withValidUUID ti $ \vt -> Just $ runPut $ putUUID vt uuid

instance Data B.ByteString where
  fromRawBytes ti (Just bs) = withValidByteString ti $ \_ -> bs
  fromRawBytes ti Nothing = withValidByteString ti $ \_ -> error "ByteString.fromRawBytes: Null value is not convertible to ByteString"
  toRawBytes ti bs = withValidByteString ti $ \_ -> Just bs
  fromRawBytesEither ti rb@(Just bs) = case ti of
    TIBigVarBinary{} -> Right bs
    TIBigBinary{} -> Right bs
    TIBigVarChar{} -> Right bs
    TIBigChar{} -> Right bs
    _ -> catchFromRawBytes ti rb
  fromRawBytesEither ti rb = catchFromRawBytes ti rb

instance Data T.Text where
  fromRawBytes ti (Just bs) = withValidTextFrom ti $ \vt -> decodeText vt bs
  fromRawBytes ti Nothing = withValidTextFrom ti $ \_ -> error "Text.fromRawBytes: Null value is not convertible to Text"
  toRawBytes ti t = withValidText ti $ \_ -> Just $ T.encodeUtf16LE t
  fromRawBytesEither ti rb@(Just bs) = case ti of
    TINVarChar{} -> utf16
    TINChar{} -> utf16
    TINText{} -> utf16
    _ -> catchFromRawBytes ti rb
    where utf16 | validUtf16LE bs = Right $! T.decodeUtf16LE bs
                | otherwise = Left "Text.fromRawBytes: invalid UTF-16"
  fromRawBytesEither ti rb = catchFromRawBytes ti rb

instance Data LB.ByteString where
  fromRawBytes ti (Just bs) = withValidByteString ti $ \_ -> LB.fromStrict bs
  fromRawBytes ti Nothing = withValidByteString ti $ \_ -> error "ByteString.fromRawBytes: Null value is not convertible to ByteString"
  toRawBytes ti bs = withValidByteString ti $ \_ -> Just (LB.toStrict bs)

instance Data LT.Text where
  fromRawBytes ti (Just bs) = withValidTextFrom ti $ \vt -> decodeLazyText vt bs
  fromRawBytes ti Nothing = withValidTextFrom ti $ \_ -> error "Text.fromRawBytes: Null value is not convertible to Text"
  toRawBytes ti t = withValidText ti $ \_ -> Just $ LB.toStrict $ LT.encodeUtf16LE t

instance Data String where
  fromRawBytes ti (Just bs) = withValidStringFrom ti $ \vt -> LT.unpack $ decodeLazyText vt bs
  fromRawBytes ti Nothing = withValidStringFrom ti $ \_ -> error "String.fromRawBytes: Null value is not convertible to String"
  toRawBytes ti s = withValidString ti $ \_ -> Just $ T.encodeUtf16LE $ T.pack s



instance Data (Maybe Bool) where
  fromRawBytes ti rb = withValidBool ti $ \vt -> runGetBool vt <$> rb
  toRawBytes ti b = withValidBool ti $ \vt ->
                    case b of
                      Nothing | (not . isIntegralN) vt -> error $ "(Maybe Bool).toRawBytes: Nothing is not convertible to " <> (show vt)
                      _ -> runPutBool vt <$> b

instance Data (Maybe Int) where
  fromRawBytes ti rb = withValidInt ti $ \vt -> (runGet (getIntegral vt)) <$> rb
  toRawBytes ti i = withValidInt ti $ \vt -> 
                    case i of
                      Nothing | (not . isIntegralN) vt -> error $ "(Maybe Int).toRawBytes: Nothing is not convertible to " <> (show vt)
                      _ -> runPut . (putIntegral vt) <$> i

instance Data (Maybe Integer) where
  fromRawBytes ti rb = withValidInteger ti $ \vt -> (runGet (getIntegral vt)) <$> rb
  toRawBytes ti i = withValidInteger ti $ \vt->
                    case i of
                      Nothing | (not . isIntegralN) vt -> error $ "(Maybe Integer).toRawBytes: Nothing is not convertible to " <> (show vt)
                      _ -> runPut . (putIntegral vt) <$> i

instance Data (Maybe Money) where
  fromRawBytes ti rb = withValidMoney ti $ \vt -> (runGet (getMoney vt)) <$> rb
  toRawBytes ti m = withValidMoney ti $ \vt -> 
                    case m of
                      Nothing | (not . isMoneyN) vt -> error $ "(Maybe Money).toRawBytes: Nothing is not convertible to " <> (show vt)
                      _ -> runPut . (putMoney vt) <$> m

instance Data (Maybe UTCTime) where
  fromRawBytes ti rb = withValidUTCTime ti $ \vt -> (runGet (getUTCTime vt)) <$> rb
  toRawBytes ti dt = withValidUTCTime ti $ \vt ->
                     case dt of
                       Nothing | (not . isUTCTimeN) vt -> error $ "(Maybe UTCTime).toRawBytes: Nothing is not convertible to " <> (show vt)
                       _ -> runPut . (putUTCTime vt) <$> dt

instance Data (Maybe Float) where
  fromRawBytes ti rb = withValidFloat ti $ \vt -> (runGet (getFloat vt)) <$> rb
  toRawBytes ti f = withValidFloat ti $ \vt ->
                    case f of
                      Nothing | (not . isFloatN) vt -> error $ "(Maybe Float).toRawBytes: Nothing is not convertible to " <> (show vt)
                      _ -> runPut . (putFloat vt) <$> f

instance Data (Maybe Double) where
  fromRawBytes ti rb = withValidDouble ti $ \vt -> (runGet (getFloat vt)) <$> rb
  toRawBytes ti f = withValidDouble ti $ \vt ->
                    case f of
                      Nothing | (not . isFloatN) vt -> error $ "(Maybe Double).toRawBytes: Nothing is not convertible to " <> (show vt)
                      _ -> runPut . (putFloat vt) <$> f


instance (HasResolution a) => Data (Maybe (Fixed a)) where
  fromRawBytes ti rb = withValidFixed ti $ \_ ->
    (\bs -> runGet (getFixed (fromIntegral $ B.length bs)) bs) <$> rb
  toRawBytes ti f = withValidFixed ti $ \vt -> runPut . putFixed vt <$> f

instance Data (Maybe UUID) where
  fromRawBytes ti rb = withValidUUID ti $ \vt -> f vt <$> rb
    where
      f :: TypeInfo -> B.ByteString -> UUID
      f vt bs = case (runGet (getUUID vt)) bs of
                  Nothing -> error "(Maybe UUID).fromRawBytes: UUID.fromBtyteString error"
                  Just (uuid) -> uuid
  toRawBytes ti m = withValidUUID ti $ \vt -> runPut . putUUID vt <$> m

instance Data (Maybe B.ByteString) where
  fromRawBytes ti rb = withValidByteString ti $ \_ -> rb
  toRawBytes ti bs = withValidByteString ti $ \_ -> bs
  
instance Data (Maybe T.Text) where
  fromRawBytes ti rb = withValidTextFrom ti $ \vt -> decodeText vt <$> rb
  toRawBytes ti t = withValidText ti $ \_ -> T.encodeUtf16LE <$> t

instance Data (Maybe LB.ByteString) where
  fromRawBytes ti rb = withValidByteString ti $ \_ -> LB.fromStrict <$> rb
  toRawBytes ti bs = withValidByteString ti $ \_ -> LB.toStrict <$> bs
  
instance Data (Maybe LT.Text) where
  fromRawBytes ti rb = withValidTextFrom ti $ \vt -> decodeLazyText vt <$> rb
  toRawBytes ti t = withValidText ti $ \_ -> LB.toStrict . LT.encodeUtf16LE <$> t

instance Data (Maybe String) where
  fromRawBytes ti rb = withValidStringFrom ti $ \vt -> LT.unpack . decodeLazyText vt <$> rb
  toRawBytes ti s = withValidString ti $ \_ -> T.encodeUtf16LE . T.pack <$> s





-- TDS 7.3 date and time types

withValidDay :: TypeInfo -> (TypeInfo -> a) -> a
withValidDay ti@TIDate g = g ti
withValidDay ti@TINull g = g ti
withValidDay ti _ = error $ "withValidDay: " <> show ti <> " is not convertible from/to Day"

withValidTimeOfDay :: TypeInfo -> (TypeInfo -> a) -> a
withValidTimeOfDay ti@(TITime _) g = g ti
withValidTimeOfDay ti@TINull g = g ti
withValidTimeOfDay ti _ = error $ "withValidTimeOfDay: " <> show ti <> " is not convertible from/to TimeOfDay"

withValidLocalTime :: TypeInfo -> (TypeInfo -> a) -> a
withValidLocalTime ti@(TIDateTime2 _) g = g ti
withValidLocalTime ti@TIDateTime4 g = g ti
withValidLocalTime ti@TIDateTime8 g = g ti
withValidLocalTime ti@TIDateTimeN4 g = g ti
withValidLocalTime ti@TIDateTimeN8 g = g ti
withValidLocalTime ti@TINull g = g ti
withValidLocalTime ti _ = error $ "withValidLocalTime: " <> show ti <> " is not convertible from/to LocalTime"

withValidZonedTime :: TypeInfo -> (TypeInfo -> a) -> a
withValidZonedTime ti@(TIDateTimeOffset _) g = g ti
withValidZonedTime ti@TINull g = g ti
withValidZonedTime ti _ = error $ "withValidZonedTime: " <> show ti <> " is not convertible from/to ZonedTime"

getLocalTime :: TypeInfo -> Get LocalTime
getLocalTime (TIDateTime2 s) = getDateTime2 s
getLocalTime ti = utcToLocalTime utc <$> getUTCTime ti

putLocalTime :: TypeInfo -> LocalTime -> Put
putLocalTime (TIDateTime2 s) lt = putDateTime2 s lt
putLocalTime ti lt = putUTCTime ti (localTimeToUTC utc lt)

getZonedTime :: TypeInfo -> Get ZonedTime
getZonedTime (TIDateTimeOffset s) = getDateTimeOffset s
getZonedTime ti = error $ "getZonedTime: " <> show ti

putZonedTime :: TypeInfo -> ZonedTime -> Put
putZonedTime (TIDateTimeOffset s) zt = putDateTimeOffset s zt
putZonedTime ti _ = error $ "putZonedTime: " <> show ti

getTimeOfDay :: TypeInfo -> Get TimeOfDay
getTimeOfDay (TITime s) = getTime s
getTimeOfDay ti = error $ "getTimeOfDay: " <> show ti

putTimeOfDay :: TypeInfo -> TimeOfDay -> Put
putTimeOfDay (TITime s) t = putTime s t
putTimeOfDay ti _ = error $ "putTimeOfDay: " <> show ti

nullError :: String -> a
nullError tn = error $ tn <> ".fromRawBytes: Null value is not convertible to " <> tn

-- | A date of its 3 bytes, read directly (no 'Get').
dayFromBytes :: B.ByteString -> Day
dayFromBytes bs
  | B.length bs == 3 = dateOfDays $ fromIntegral (B.unsafeIndex bs 0)
                                 .|. fromIntegral (B.unsafeIndex bs 1) `shiftL` 8
                                 .|. fromIntegral (B.unsafeIndex bs 2) `shiftL` 16
  | otherwise = runGet getDate bs

instance Data Day where
  fromRawBytes ti rb = withValidDay ti $ \_ -> maybe (nullError "Day") dayFromBytes rb
  toRawBytes ti d = withValidDay ti $ \_ -> Just $ runPut $ putDate d
  fromRawBytesEither TIDate (Just bs) | B.length bs == 3 = Right $! dayFromBytes bs
  fromRawBytesEither ti rb = catchFromRawBytes ti rb

instance Data (Maybe Day) where
  fromRawBytes ti rb = withValidDay ti $ \_ -> dayFromBytes <$> rb
  toRawBytes ti d = withValidDay ti $ \_ -> runPut . putDate <$> d

instance Data TimeOfDay where
  fromRawBytes ti rb = withValidTimeOfDay ti $ \vt -> maybe (nullError "TimeOfDay") (runGet (getTimeOfDay vt)) rb
  toRawBytes ti t = withValidTimeOfDay ti $ \vt -> Just $ runPut $ putTimeOfDay vt t

instance Data (Maybe TimeOfDay) where
  fromRawBytes ti rb = withValidTimeOfDay ti $ \vt -> runGet (getTimeOfDay vt) <$> rb
  toRawBytes ti t = withValidTimeOfDay ti $ \vt -> runPut . putTimeOfDay vt <$> t

instance Data LocalTime where
  fromRawBytes ti rb = withValidLocalTime ti $ \vt -> maybe (nullError "LocalTime") (runGet (getLocalTime vt)) rb
  toRawBytes ti t = withValidLocalTime ti $ \vt -> Just $ runPut $ putLocalTime vt t

instance Data (Maybe LocalTime) where
  fromRawBytes ti rb = withValidLocalTime ti $ \vt -> runGet (getLocalTime vt) <$> rb
  toRawBytes ti t = withValidLocalTime ti $ \vt -> runPut . putLocalTime vt <$> t

instance Data ZonedTime where
  fromRawBytes ti rb = withValidZonedTime ti $ \vt -> maybe (nullError "ZonedTime") (runGet (getZonedTime vt)) rb
  toRawBytes ti t = withValidZonedTime ti $ \vt -> Just $ runPut $ putZonedTime vt t

instance Data (Maybe ZonedTime) where
  fromRawBytes ti rb = withValidZonedTime ti $ \vt -> runGet (getZonedTime vt) <$> rb
  toRawBytes ti t = withValidZonedTime ti $ \vt -> runPut . putZonedTime vt <$> t



-- | Resolve a @sql_variant@ value into the type and the value it holds.
-- Other types are returned as they are.
--
-- [\[MS-TDS\] 2.2.5.5.4 SQL_VARIANT Values](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/2435ed85-8a5b-4aa4-b3e5-d1d8b6fb0dc6)
unwrapVariant :: TypeInfo -> RawBytes -> (TypeInfo, RawBytes)
unwrapVariant (TIVariant _) Nothing = (TINull, Nothing)
unwrapVariant (TIVariant _) (Just bs) = Get.runGet f (LB.fromStrict bs)
  where
    f :: Get (TypeInfo, RawBytes)
    f = do
      baseType <- Get.getWord8
      propLen <- Get.getWord8
      props <- Get.getLazyByteString (fromIntegral propLen)
      value <- LB.toStrict <$> Get.getRemainingLazyByteString
      let ti = case baseType of
            0x6a -> Get.runGet (TIDecimalN <$> Get.getWord8 <*> Get.getWord8) props
            0x6c -> Get.runGet (TINumericN <$> Get.getWord8 <*> Get.getWord8) props
            0xa7 -> Get.runGet (TIBigVarChar <$> Get.getWord16le <*> getCollation) props
            0xaf -> Get.runGet (TIBigChar <$> Get.getWord16le <*> getCollation) props
            0xe7 -> Get.runGet (TINVarChar <$> Get.getWord16le <*> getCollation) props
            0xef -> Get.runGet (TINChar <$> Get.getWord16le <*> getCollation) props
            0xa5 -> Get.runGet (TIBigVarBinary <$> Get.getWord16le) props
            0xad -> Get.runGet (TIBigBinary <$> Get.getWord16le) props
            0x24 -> TIGUID
            0x29 -> TITime $ LB.head props
            0x2a -> TIDateTime2 $ LB.head props
            0x2b -> TIDateTimeOffset $ LB.head props
            -- fixed length types and date have no properties
            _ -> Get.runGet getTypeInfo (LB.singleton baseType)
      return (ti, Just value)
unwrapVariant ti rb = (ti, rb)
