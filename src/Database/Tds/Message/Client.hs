{-# OPTIONS_HADDOCK hide #-}
-- Stream Types:    https://msdn.microsoft.com/en-us/library/dd303435.aspx
-- Data Types:      https://msdn.microsoft.com/en-us/library/dd305325.aspx
-- Data Stream:     https://msdn.microsoft.com/en-us/library/dd340794.aspx
-- Client Messages: https://msdn.microsoft.com/en-us/library/dd341027.aspx


module Database.Tds.Message.Client ( Login7
                                   , tdsVersion
                                   , tdsVersion71
                                   , tdsVersion72
                                   , tdsVersion73A
                                   , tdsVersion73B
                                   , tdsVersion74
                                   , defaultLogin7
                                   , l7TdsVersion
                                   , l7FeatureExt
                                   , FeatureExt (..)
                                   , FedAuthLibrary (..)
                                   , l7PacketSize
                                   , l7ClientProgVer
                                   , l7ConnectionID
                                   , l7OptionFlags1
                                   , l7OptionFlags2
                                   , l7OptionFlags3
                                   , l7TypeFlags
                                   , l7TimeZone
                                   , l7Collation
                                   , l7CltIntName
                                   , l7Language
                                   , l7ClientPID
                                   , l7ClientMacAddr
                                   , l7ClientHostName
                                   , l7AppName
                                   , l7ServerName
                                   , l7UserName
                                   , l7Password
                                   , l7Database
                                   
                                   , SqlBatch (..)
                                   
                                   , RpcRequest (..)
                                   
                                   , RpcReqBatch (..)
                                   , ProcID (..)
                                   , ProcName (..)
                                   , OptionFlags (..)
                                   
                                   , RpcReqBatchParam (..)
                                   , ParamName (..)
                                   , StatusFlag (..)
                                   , TvpTypeName (..)

                                   , BulkLoad (..)
                                   , BulkColumn (..)
                                   , putBulkLoad

                                   , AllHeaders (..)
                                   , StreamHeader (..)
                                   , transactionHeaders
                                   , putAllHeaders
                                   , putRpcRequest72
                                   ) where

import Data.Monoid(mempty)

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB

import qualified Data.Text as T
import qualified Data.Text.Encoding as T

import Data.Word (Word8(..),Word16(..),Word32(..),Word64(..))
import Data.Int (Int8(..),Int16(..),Int32(..),Int64(..))

import Data.Binary (Put(..),Get(..),Binary(..))
import qualified Data.Binary.Put as Put
import qualified Data.Binary.Get as Get

import Data.Bits ((.&.),(.|.),xor,shift)

import Control.Monad (foldM,foldM_,when)
import Data.List (intersperse)

import Database.Tds.Message.Prelogin
import Database.Tds.Message.DataStream
import Database.Tds.Primitives.Collation




-- | [\[MS-TDS\] 2.2.6.4 LOGIN7](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/773a62b6-ee89-4c02-9e5e-344882630aac)
data Login7 = Login7 { l7TdsVersion :: !Word32
                     , l7PacketSize :: !Word32
                     , l7ClientProgVer :: !Word32
                     , l7ConnectionID :: !Word32
                     , l7OptionFlags1 :: !Word8
                     , l7OptionFlags2 :: !Word8
                     , l7OptionFlags3 :: !Word8
                     , l7TypeFlags :: !Word8
                     , l7TimeZone :: !Int32
                     , l7Collation :: !Collation32
                     , l7CltIntName :: !T.Text
                     , l7Language :: !T.Text
                     , l7ClientPID :: !Word32
                     , l7ClientMacAddr :: !B.ByteString
                     , l7ClientHostName :: !T.Text
                     , l7AppName :: !T.Text
                     , l7ServerName :: !T.Text
                     , l7UserName :: !T.Text
                     , l7Password :: !T.Text
                     , l7Database :: !T.Text
                     , l7FeatureExt :: ![FeatureExt] -- ^ TDS 7.4 or later
                     }
            deriving (Show)


-- | [\[MS-TDS\] 2.2.6.4 LOGIN7 FeatureExt](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/773a62b6-ee89-4c02-9e5e-344882630aac)
data FeatureExt = -- | FEDAUTH (0x02)
                  FeatureExtFedAuth !FedAuthLibrary !Bool -- ^ library, fFedAuthEcho (FEDAUTHREQUIRED in the PRELOGIN response)
                  -- | Any other feature: FeatureId and FeatureData
                | FeatureExtRaw !Word8 !B.ByteString
                deriving (Show)

data FedAuthLibrary = -- | The client has acquired the token (UTF-16LE JWT) and an optional nonce (32 bytes)
                      FedAuthSecurityToken !B.ByteString !(Maybe B.ByteString)
                      -- | MSAL / ADAL workflow (the server sends FEDAUTHINFO)
                    | FedAuthMSAL !Word8
                    deriving (Show)

putFeatureExt :: FeatureExt -> Put
putFeatureExt fe = do
  let (fid, dat) = case fe of
        FeatureExtRaw i d -> (i, d)
        FeatureExtFedAuth lib echo ->
          let echoBit = if echo then 0x01 else 0x00
          in (0x02, LB.toStrict $ Put.runPut $ case lib of
                FedAuthSecurityToken token mnonce -> do
                  Put.putWord8 $ (0x01 `shift` 1) .|. echoBit
                  Put.putWord32le $ fromIntegral $ B.length token
                  Put.putByteString token
                  mapM_ Put.putByteString mnonce
                FedAuthMSAL workflow -> do
                  Put.putWord8 $ (0x02 `shift` 1) .|. echoBit
                  Put.putWord8 workflow)
  Put.putWord8 fid
  Put.putWord32le $ fromIntegral $ B.length dat
  Put.putByteString dat

featureExtBytes :: [FeatureExt] -> B.ByteString
featureExtBytes [] = mempty
featureExtBytes fes = LB.toStrict $ Put.runPut $ mapM_ putFeatureExt fes >> Put.putWord8 0xff


-- | The TDS version 'defaultLogin7' requests (7.1)
tdsVersion :: Word32
tdsVersion = tdsVersion71

tdsVersion71, tdsVersion72, tdsVersion73A, tdsVersion73B, tdsVersion74 :: Word32
tdsVersion71  = 0x71000001 -- ^ SQL Server 2000 SP1
tdsVersion72  = 0x72090002 -- ^ SQL Server 2005
tdsVersion73A = 0x730A0003 -- ^ SQL Server 2008
tdsVersion73B = 0x730B0003 -- ^ SQL Server 2008 R2
tdsVersion74  = 0x74000004 -- ^ SQL Server 2012 or later, Azure SQL
-- [MEMO]
-- tds70Version = 0x70000000
-- tds71Version = 0x71000001
-- tds72Version = 0x72090002
-- tds73Version = 0x730B0003
-- tds74Version = 0x74000004


defaultLogin7 :: Login7
defaultLogin7 = Login7 { l7TdsVersion = tdsVersion
                         , l7PacketSize = 4096
                         , l7ClientProgVer = 0 -- [MEMO] 0x0683f2f8, 0x00000007
                         , l7ConnectionID = 0
                         , l7OptionFlags1 = 0x80 + 0x40 + 0x20
                         , l7OptionFlags2 = 0  -- [MEMO] 0x02 + 0x01
                         , l7OptionFlags3 = 0
                         , l7TypeFlags = 0
                         , l7TimeZone = 0  -- [MEMO] -120
                         , l7Collation = 0x00000000  -- [MEMO] 0x36040000, 0x1104d000, 0x09040000
                         , l7CltIntName = mempty -- [MDMO] "DB-Library", "OLEDB", "ODBC"
                         , l7Language = mempty -- [MEMO] "us_english"
                         , l7ClientPID = 0
                         , l7ClientMacAddr = mempty
                         , l7ClientHostName = mempty
                         , l7AppName = mempty
                         , l7ServerName = mempty
                         , l7UserName = mempty
                         , l7Password = mempty
                         , l7Database = mempty
                         , l7FeatureExt = []
                         }


-- | [MS-TDS 2.2.6.4] LOGIN7
--
-- TDS 7.2 adds ibChangePassword / cchChangePassword and cbSSPILong to the
-- fixed part. With FeatureExt (TDS 7.4), the "unused" offset (ibExtension)
-- points to a DWORD holding the offset of the FeatureExt block, and
-- fExtension (OptionFlags3 0x10) is set.
putLogin7 :: Login7 -> Put
putLogin7 x = do
  Put.putWord32le $ fromIntegral totalLen  -- payload length
  Put.putWord32le $ l7TdsVersion x
  Put.putWord32le $ l7PacketSize x    -- packet size
  Put.putWord32le $ l7ClientProgVer x -- client program version
  Put.putWord32le $ l7ClientPID x     -- client pid
  Put.putWord32le $ l7ConnectionID x  -- connect id
  Put.putWord8 $ l7OptionFlags1 x     -- flag1
  Put.putWord8 $ l7OptionFlags2 x     -- flag2
  Put.putWord8 $ l7TypeFlags x        -- sql type
  Put.putWord8 $ optionFlags3         -- flag3
  Put.putInt32le $ l7TimeZone x       -- tz
  Put.putWord32be $ l7Collation x     -- collation

  -- offsets and lengths (in characters, in bytes for ibExtension)
  mapM_ (\(o,l) -> Put.putWord16le (fromIntegral o) >> Put.putWord16le (fromIntegral l)) $ take 9 offsLens
  Put.putByteString $ B.take 6 $ l7ClientMacAddr x <> B.replicate 6 0 -- mac address
  mapM_ (\(o,l) -> Put.putWord16le (fromIntegral o) >> Put.putWord16le (fromIntegral l)) $ drop 9 offsLens
  if tds72
    then Put.putWord32le 0 -- cbSSPILong
    else return ()

  mapM_ Put.putByteString fields
  Put.putByteString featureExt

    where
      tds72 = l7TdsVersion x >= 0x72000000
      featureExt = featureExtBytes $ l7FeatureExt x
      hasExt = not (B.null featureExt)

      optionFlags3 = if hasExt then l7OptionFlags3 x .|. 0x10 else l7OptionFlags3 x

      headerLen = 86 + (if tds72 then 4 + 4 else 0) -- + ibChangePassword/cchChangePassword + cbSSPILong

      cryptPassword :: B.ByteString -> B.ByteString
      cryptPassword = B.map (\c -> (shift c 4 .|. shift c (-4)) `xor` 0xa5)

      enc = T.encodeUtf16LE

      -- (data, length in the fixed part)
      fieldsWithLen :: [(B.ByteString, Int)]
      fieldsWithLen =
        let chars bs = (bs, B.length bs `div` 2)
            extension = if hasExt then (B.replicate 4 0, 4) else (mempty, 0) -- placeholder, see below
        in [ chars $ enc $ l7ClientHostName x
           , chars $ enc $ l7UserName x
           , chars $ cryptPassword $ enc $ l7Password x
           , chars $ enc $ l7AppName x
           , chars $ enc $ l7ServerName x
           , extension
           , chars $ enc $ l7CltIntName x
           , chars $ enc $ l7Language x
           , chars $ enc $ l7Database x
           , (mempty, 0) -- SSPI
           , chars mempty -- AtchDBFile
           ] <> (if tds72 then [chars mempty] else []) -- ChangePassword

      offsLens :: [(Int, Int)]
      offsLens = snd $ foldl (\(o, acc) (bs, l) -> (o + B.length bs, acc <> [(o, l)])) (headerLen, []) fieldsWithLen

      fieldsEnd = headerLen + sum (map (B.length . fst) fieldsWithLen)

      -- the extension DWORD holds the offset of the FeatureExt block
      fields = map (\(i, (bs, _)) -> if i == (5 :: Int) && hasExt
                                      then LB.toStrict $ Put.runPut $ Put.putWord32le $ fromIntegral fieldsEnd
                                      else bs)
               $ zip [0..] fieldsWithLen

      totalLen = fieldsEnd + B.length featureExt


getLogin7 :: Get Login7
getLogin7 = undefined -- [TODO] implement get function


instance Binary Login7 where
  put = putLogin7
  get = getLogin7
  




-- | [\[MS-TDS\] 2.2.6.7 SQLBatch](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/f2026cd3-9a46-4a3f-9a08-f63140bcbbe3)
newtype SqlBatch  = SqlBatch T.Text
                  deriving (Show)


putSqlBatch :: SqlBatch -> Put
putSqlBatch (SqlBatch sql) = Put.putByteString $ T.encodeUtf16LE sql

getSqlBatch :: Get SqlBatch
getSqlBatch = undefined -- [TODO] implement get function


instance Binary SqlBatch where
  put = putSqlBatch
  get = getSqlBatch



type ParamName = T.Text
type StatusFlag = Word8

-- | A parameter of an RPC request: a value, or a table-valued parameter
-- (TDS 7.3+): the table type, the types of its columns and the rows.
data RpcReqBatchParam = RpcReqBatchParam !ParamName !StatusFlag !TypeInfo !RawBytes
                      | RpcReqBatchTvp !ParamName !StatusFlag !TvpTypeName ![TypeInfo] ![[RawBytes]]
                      deriving (Show)

-- | The name of a table type: database (empty), schema, type name. The type
-- name may be empty when calling a stored procedure (the server takes the
-- type of the parameter).
data TvpTypeName = TvpTypeName !T.Text !T.Text !T.Text
                 deriving (Show)


type ProcID = Word16
type ProcName = T.Text
type OptionFlags = Word16

data RpcReqBatch = RpcReqBatchProcId !ProcID !OptionFlags ![RpcReqBatchParam]
                 | RpcReqBatchProcName !ProcName !OptionFlags ![RpcReqBatchParam]
                 deriving (Show)


-- | [\[MS-TDS\] 2.2.6.6 RPC Request](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/619c43b6-9495-4a58-9e49-a4950db245b3)
newtype RpcRequest = RpcRequest [RpcReqBatch]
                   deriving (Show)
                    





putRpcReqBatch :: RpcReqBatch -> Put
putRpcReqBatch (RpcReqBatchProcId pid flgs pds) = do
  Put.putWord16le 0xffff
  Put.putWord16le pid
  Put.putWord16le flgs
  mapM_ putRpcReqBatchParam pds
  
putRpcReqBatch (RpcReqBatchProcName pn flgs pds) = do
  let bs = T.encodeUtf16LE pn
  Put.putWord16le $ fromIntegral $ B.length bs `div` 2 -- [MEMO] length in UTF-16 code units
  Put.putByteString bs
  Put.putWord16le flgs
  mapM_ putRpcReqBatchParam pds
  

putRpcReqBatchParam :: RpcReqBatchParam -> Put
putRpcReqBatchParam (RpcReqBatchParam pn sf ti val) = do
  let bs = T.encodeUtf16LE pn
  Put.putWord8 $ fromIntegral $ B.length bs `div` 2 -- [MEMO] length in UTF-16 code units
  Put.putByteString bs
  Put.putWord8 sf
  put ti
  putRawBytes ti val
  return ()

-- [MS-TDS] 2.2.5.5.5 Table Valued Parameter
putRpcReqBatchParam (RpcReqBatchTvp pn sf (TvpTypeName db schema tn) tis rows) = do
  putBVarChar pn
  Put.putWord8 sf
  Put.putWord8 0xf3 -- TVP_TYPE
  putBVarChar db
  putBVarChar schema
  putBVarChar tn
  -- TVP_COLMETADATA
  Put.putWord16le $ fromIntegral $ length tis
  mapM_ (\ti -> do
           Put.putWord32le 0      -- UserType
           Put.putWord16le 0x0001 -- Flags: fNullable
           put ti
           Put.putWord8 0         -- ColName: empty
        ) tis
  Put.putWord8 0x00 -- TVP_END_TOKEN (no ordering / unique metadata)
  mapM_ (\vals -> do
           Put.putWord8 0x01 -- TVP_ROW_TOKEN
           sequence_ $ zipWith putRawBytes tis vals
        ) rows
  Put.putWord8 0x00 -- TVP_END_TOKEN

-- | B_VARCHAR: length in UTF-16 code units (1 byte) and the UTF-16LE text
putBVarChar :: T.Text -> Put
putBVarChar t = do
  let bs = T.encodeUtf16LE t
  Put.putWord8 $ fromIntegral $ B.length bs `div` 2
  Put.putByteString bs


-- | TDS 7.1 encoding (each batch followed by 0x80)
putRpcRequest :: RpcRequest -> Put
putRpcRequest (RpcRequest bts) = mapM_ (\bt -> putRpcReqBatch bt >> Put.putWord8 0x80) bts -- [MEMO] split by 0x80

-- | TDS 7.2 or later: batches separated by 0xff (BatchFlag), no trailing separator
putRpcRequest72 :: RpcRequest -> Put
putRpcRequest72 (RpcRequest bts) = sequence_ $ intersperse (Put.putWord8 0xff) $ map putRpcReqBatch bts

getRpcRequest :: Get RpcRequest
getRpcRequest = undefined -- [TODO] implement get function


instance Binary RpcRequest where
  put = putRpcRequest
  get = getRpcRequest







-- | [\[MS-TDS\] 2.2.6.1 Bulk Load BCP](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/88176081-df75-4b24-bcfb-4c16ff03cbfa):
-- the data of an @INSERT BULK@ statement, sent after the statement. The
-- columns (the same names and types as in the statement) and the rows.
data BulkLoad = BulkLoad ![BulkColumn] ![[RawBytes]]
              deriving (Show)

-- | A column of a bulk load: name, flags and type. The flags (as in the
-- COLMETADATA of the table: 0x0001 nullable, ...) and the type must be those
-- of the column of the table.
data BulkColumn = BulkColumn !T.Text !Word16 !TypeInfo
                deriving (Show)

-- | Encode a bulk load for a TDS version (the sizes of the user type and of
-- the row count differ before TDS 7.2): a COLMETADATA token, a ROW token for
-- each row and a DONE token.
putBulkLoad :: Word32 -> BulkLoad -> Put
putBulkLoad ver (BulkLoad cols rows) = do
  -- COLMETADATA
  Put.putWord8 0x81
  Put.putWord16le $ fromIntegral $ length cols
  mapM_ (\(BulkColumn name flags ti) -> do
           if tds72 then Put.putWord32le 0 else Put.putWord16le 0 -- UserType
           Put.putWord16le flags
           put ti
           -- TableName of text / ntext / image: an empty US_VARCHAR
           -- (a single US_VARCHAR even since TDS 7.2, unlike the COLMETADATA
           -- sent by the server, which has NumParts)
           when (isLob ti) $ Put.putWord16le 0
           putBVarChar name
        ) cols
  -- ROW
  mapM_ (\vals -> do
           Put.putWord8 0xd1
           sequence_ $ zipWith putValue tis vals
        ) rows
  -- DONE
  Put.putWord8 0xfd
  Put.putWord16le 0 -- Status
  Put.putWord16le 0 -- CurCmd
  if tds72 then Put.putWord64le 0 else Put.putWord32le 0 -- DoneRowCount
  where
    tds72 = ver >= 0x72000000
    tis = [ ti | BulkColumn _ _ ti <- cols ]
    -- PLP values with an unknown total length (as SqlClient sends them)
    putValue ti (Just bs) | isPLP ti = do
      Put.putWord64le 0xfffffffffffffffe
      mapM_ (\c -> Put.putWord32le (fromIntegral (B.length c)) >> Put.putByteString c) $ filter (not . B.null) $ LB.toChunks bs
      Put.putWord32le 0
    -- text / ntext / image: a text pointer and a timestamp (any value:
    -- 0xff as SqlClient sends), then the length and the data; NULL is an
    -- empty text pointer
    putValue ti v | isLob ti = case v of
      Nothing -> Put.putWord8 0
      Just bs -> do
        Put.putWord8 16
        Put.putByteString (B.replicate 24 0xff) -- text pointer (16), timestamp (8)
        Put.putWord32le (fromIntegral (LB.length bs))
        Put.putLazyByteString bs
    putValue ti v = putRawBytes ti v
    isLob ti = case ti of
      TIText _ _ -> True
      TINText _ _ -> True
      TIImage _ -> True
      _ -> False


-- | [\[MS-TDS\] 2.2.5.3 ALL_HEADERS](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/e17e54ae-0fac-48b7-b8a8-c267b2a5f8f8)
-- Required before SQLBatch and RPC requests since TDS 7.2.
newtype AllHeaders = AllHeaders [StreamHeader]
                   deriving (Show)

data StreamHeader = -- | Transaction descriptor (from ENVCHANGE BeginTransaction, 0 outside a transaction) and outstanding request count
                    SHTransactionDescriptor !Word64 !Word32
                    -- | Any other header: type and data
                  | SHRaw !Word16 !B.ByteString
                  deriving (Show)

transactionHeaders :: Word64 -> AllHeaders
transactionHeaders desc = AllHeaders [SHTransactionDescriptor desc 1]

putAllHeaders :: AllHeaders -> Put
putAllHeaders (AllHeaders hs) = do
  let bss = map headerBytes hs
  Put.putWord32le $ fromIntegral $ 4 + sum (map B.length bss)
  mapM_ Put.putByteString bss
  where
    headerBytes :: StreamHeader -> B.ByteString
    headerBytes h =
      let (ty, dat) = case h of
            SHTransactionDescriptor d c -> (0x0002, LB.toStrict $ Put.runPut $ Put.putWord64le d >> Put.putWord32le c)
            SHRaw t d -> (t, d)
      in LB.toStrict $ Put.runPut $ do
           Put.putWord32le $ fromIntegral $ 4 + 2 + B.length dat
           Put.putWord16le ty
           Put.putByteString dat
