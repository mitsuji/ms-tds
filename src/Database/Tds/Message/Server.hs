{-# OPTIONS_HADDOCK hide #-}
-- Stream Types:    https://msdn.microsoft.com/en-us/library/dd303435.aspx
-- Data Types:      https://msdn.microsoft.com/en-us/library/dd305325.aspx
-- Data Stream:     https://msdn.microsoft.com/en-us/library/dd340794.aspx
-- Server Messages: https://msdn.microsoft.com/en-us/library/dd357167.aspx


module Database.Tds.Message.Server ( TokenStreams (..)
                                   , TokenStream (..)
                                   , getTokenStreamsWith
                                   , TokenParserState
                                   , tokenParserState
                                   , getTokenStream
                                   , routingInfo
                                   
                                   , AltMetaData (..)
                                   , AltRowData (..)
                                   
                                   , ColProperty (..)
                                   , CPColNum (..)
                                   , CPTableNum (..)
                                   , CPStatus (..)
                                   , CPColName (..)

                                   , ColMetaData (..)
                                   , MetaColumnData (..)
                                   , MCDUserType (..)
                                   , MCDFlags (..)
                                   , MCDTableName (..)
                                   , MCDColName (..)

                                   , Done (..)
                                   , DoneStatus (..)
                                   , DoneCurCmd (..)
                                   , DoneRowCount (..)

                                   , ECType (..)
                                   , ECNewValue (..)
                                   , ECOldValue (..)

                                   , Info (..)
                                   , InfoNumber (..)
                                   , InfoState (..)
                                   , InfoClass (..)
                                   , InfoMsgText (..)
                                   , InfoServerName (..)
                                   , InfoProcName (..)
                                   , InfoLineNumber (..)

                                   , LAInterface (..)
                                   , LATdsVersion (..)
                                   , LAProgName (..)
                                   , LAProgVersion (..)
                                   
                                   , Offset (..)
                                   , OffsetIdentifier (..)
                                   , OffsetLength (..)
                                   
                                   , ReturnValue (..)
                                   , RVParamOrdinal (..)
                                   , RVParamName (..)
                                   , RVStatus (..)
                                   , RVUserType (..)
                                   , RVFlags (..)
                                   
                                   , RowColumnData (..)
                                   , TextPointer (..)
                                   , TimeStamp (..)

                                   ) where

import Control.Applicative((<$>),(<*>))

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

import Control.Monad.State (StateT(..),evalStateT,put,get,modify)
import Control.Monad.Trans (lift)

import Database.Tds.Message.Prelogin
import Database.Tds.Message.DataStream



type MCDUserType = Word32 -- [MEMO] Word16 before TDS 7.2
type MCDFlags = Word16
type MCDTableName = T.Text
type MCDColName = T.Text

data MetaColumnData = MetaColumnData !MCDUserType !MCDFlags !TypeInfo !(Maybe MCDTableName) !MCDColName
                    deriving (Show)


type RVParamOrdinal = Word16
type RVParamName = T.Text
type RVStatus = Word8
type RVUserType = Word32 -- [MEMO] Word16 before TDS 7.2
type RVFlags = Word16

data ReturnValue = ReturnValue !RVParamOrdinal !RVParamName !RVStatus !RVUserType !RVFlags !TypeInfo !RawBytes
                 deriving (Show)


-- [MEMO] not newtype for (TDS 7.4 CekTable)
data ColMetaData = ColMetaData ![MetaColumnData]
                 deriving (Show)


-- [TODO] implement data type
data AltMetaData = AltMetaData
                 deriving (Show)

-- [TODO] implement data type
data AltRowData = AltRowData
                deriving (Show)


type OffsetIdentifier = Word16
type OffsetLength = Word16

data Offset = Offset !OffsetIdentifier !OffsetLength
            deriving (Show)


-- | Parser state: the TDS version (decides the size of some fields) and the
-- last COLMETADATA.
-- | The TDS version, the last COLMETADATA (and ALTMETADATA), and the readers
-- of the columns of a row, made once from the COLMETADATA.
data MetaData = MetaData !Word32 !(Maybe ColMetaData) !(Maybe AltMetaData) RowReaders
              deriving (Show)

newtype RowReaders = RowReaders [Get RowColumnData]

instance Show RowReaders where
  show (RowReaders rs) = "RowReaders <" <> show (length rs) <> " columns>"

-- | TDS 7.2 or later
isTds72 :: Word32 -> Bool
isTds72 v = v >= 0x72000000



type TextPointer = B.ByteString
type TimeStamp = Word64

data RowColumnData = RCDOrdinal !RawBytes
                   | RCDLarge !(Maybe TextPointer) !(Maybe TimeStamp) !RawBytes
                   deriving (Show)


type CPColNum = Word8
type CPTableNum = Word8
type CPStatus = Word8
type CPColName = T.Text
data ColProperty = ColProperty !CPColNum !CPTableNum !CPStatus !(Maybe CPColName)
                 deriving (Show)

type DoneStatus = Word16
type DoneCurCmd = Word16
type DoneRowCount = Int64 -- [MEMO] Int32 before TDS 7.2, unsigned 64bit since TDS 7.2
data Done = Done !DoneStatus !DoneCurCmd !DoneRowCount
          deriving (Show)

type ECType = Word8 -- [TODO] To be detailed
type ECNewValue = B.ByteString
type ECOldValue = B.ByteString

type InfoNumber = Int32
type InfoState = Word8
type InfoClass = Word8
type InfoMsgText = T.Text
type InfoServerName = T.Text
type InfoProcName = T.Text
type InfoLineNumber = Int32 -- [MEMO] Word16 before TDS 7.2
data Info = Info !InfoNumber !InfoState !InfoClass !InfoMsgText !InfoServerName !InfoProcName !InfoLineNumber
          deriving (Show)

type LAInterface = Word8
type LATdsVersion = Word32
type LAProgName = T.Text
type LAProgVersion = Word32 -- [TODO] split bytes

-- | [\[MS-TDS\] 2.2.7 Packet Data Token Stream Definition](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/67b6113c-d722-42d1-902c-3f6e8de09173)
data TokenStream =
                 -- | [\[MS-TDS\] 2.2.7.1 ALTMETADATA](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/004bba4a-8c23-4d7b-ab2c-d9e7ba864cd0) (not supprted)
                   TSAltMetaData !AltMetaData

                 -- | [\[MS-TDS\] 2.2.7.2 ALTROW](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/d1c42761-6a64-43ab-8a55-fccb210ac073) (not supprted)
                 | TSAltRow !AltRowData

                 -- | [\[MS-TDS\] 2.2.7.3 COLINFO](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/aa8466c5-ca3d-48ca-a638-7c1becebe754)
                 | TSColInfo ![ColProperty]

                 -- | [\[MS-TDS\] 2.2.7.4 COLMETADATA](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/58880b9f-381c-43b2-bf8b-0727a98c4f4c)
                 | TSColMetaData !(Maybe ColMetaData)

                 -- | [\[MS-TDS\] 2.2.7.5 DONE](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/3c06f110-98bd-4d5b-b836-b1ba66452cb7)
                 | TSDone !Done

                 -- | [\[MS-TDS\] 2.2.7.6 DONEINPROC](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/43e891c5-f7a1-432f-8f9f-233c4cd96afb)
                 | TSDoneInProc !Done

                 -- | [\[MS-TDS\] 2.2.7.7 DONEPROC](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/65e24140-edea-46e5-b710-209af2016195)
                 | TSDoneProc !Done

                 -- | [\[MS-TDS\] 2.2.7.8 ENVCHANGE](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/2b3eb7e5-d43d-4d1b-bf4d-76b9e3afc791)
                 | TSEnvChange !ECType !ECNewValue !ECOldValue

                 -- | [\[MS-TDS\] 2.2.7.9 ERROR](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/9805e9fa-1f8b-4cf8-8f78-8d2602228635)
                 | TSError !Info

                 -- | [\[MS-TDS\] 2.2.7.12 INFO](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/284bb815-d083-4ed5-b33a-bdc2492e322b)
                 | TSInfo !Info

                 -- | [\[MS-TDS\] 2.2.7.13 LOGINACK](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/490e563d-cc6e-4c86-bb95-ef0186b98032)
                 | TSLoginAck !LAInterface !LATdsVersion !LAProgName !LAProgVersion

                 -- | [\[MS-TDS\] 2.2.7.15 OFFSET](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/8d0b37ff-20c1-439e-8f31-1d7f136249b5) (not tested)
                 | TSOffset !Offset
                   
                 -- | [\[MS-TDS\] 2.2.7.16 ORDER](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/252759be-9d74-4435-809d-d55dd860ea78)
                 | TSOrder ![Word16]
                   
                 -- | [\[MS-TDS\] 2.2.7.17 RETURNSTATUS](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/c719f199-e71b-4187-90b9-94f78bd1870e)
                 | TSReturnStatus !Int32
                   
                 -- | [\[MS-TDS\] 2.2.7.18 RETURNVALUE](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/7091f6f6-b83d-4ed2-afeb-ba5013dfb18f)
                 | TSReturnValue !ReturnValue
                   
                 -- | [\[MS-TDS\] 2.2.7.19 ROW](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/3840ef93-3b10-4aca-9fd1-a210b8bb6d0c)
                 | TSRow ![RowColumnData]
                 
                 -- | [\[MS-TDS\] 2.2.7.21 SSPI](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/07e2bb7b-8ba6-445f-89b1-cc76d8bfa9c6) (not tested)
                 | TSSSPI !B.ByteString
                 
                 -- | [\[MS-TDS\] 2.2.7.22 TABNAME](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/140e3348-da08-409a-b6c3-f0fc9cee2d6e)
                 | TSTabName ![[T.Text]]

                 -- | [\[MS-TDS\] 2.2.7.11 FEATUREEXTACK](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/2eb82f8e-11f0-46dc-b42d-27302fa4701a): (FeatureId, FeatureAckData)
                 | TSFeatureExtAck ![(Word8, B.ByteString)]

                 -- | [\[MS-TDS\] 2.2.7.12 FEDAUTHINFO](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/0e4486d6-d407-4962-9803-0c1a4d4d87ce): (FedAuthInfoID, data) (0x01: STSURL, 0x02: SPN)
                 | TSFedAuthInfo ![(Word8, T.Text)]

                 -- | [\[MS-TDS\] 2.2.7.21 SESSIONSTATE](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/626b4ab0-e8a2-4e8e-a8f5-bc7a9ec3a1ab) (raw data)
                 | TSSessionState !B.ByteString

                 deriving (Show)


getTokenStreamS :: StateT MetaData Get TokenStream
getTokenStreamS = do
  pt <- lift Get.getWord8
  case pt of
    0x88 -> getAltMetaDataS
    0xd3 -> getAltRowS
    0xa5 -> lift getColInfo
    0x81 -> getColMetaDataS
    0xfd -> getDone
    0xff -> getDoneInProc
    0xfe -> getDoneProc
    0xe3 -> lift getEnvChange
    0xaa -> getError
    0xab -> getInfo
    0xad -> getLoginAckS
    0x78 -> lift getOffset
    0xa9 -> lift getOrder
    0x79 -> lift getReturnStatus
    0xac -> getReturnValue
    0xd1 -> getRowS
    0xed -> lift getSSPI
    0xa4 -> lift getTabName
    0xd2 -> getNbcRowS
    0xae -> lift getFeatureExtAck
    0xee -> lift getFedAuthInfo
    0xe4 -> lift getSessionState
    _ -> lift $ getOther pt
  where

     -- [TODO] find SQL statement that generates this type of packet, implementation
    getAltMetaDataS :: StateT MetaData Get TokenStream
    getAltMetaDataS =
      fail "getTokenStreamS.getAltMetaDataS: packet type ALTMEATADA not supportd"
--      return $ TSAltMetaData AltMetaData

    -- [TODO] find SQL statement that generates this type of packet, implementation
    getAltRowS :: StateT MetaData Get TokenStream
    getAltRowS =
      fail "getTokenStreamS.getAltRowS: packet type ALTROW not supportd"
--      return $ TSAltRow AltRowData
    
    getColInfo :: Get TokenStream
    getColInfo = do
      len <- fromIntegral <$> Get.getWord16le
      bs  <- Get.getLazyByteString len
      return $ TSColInfo $ Get.runGet (getColProperties len) bs
      where
        getColProperties :: Int64 -> Get [ColProperty]
        getColProperties len = f
          where
            f :: Get [ColProperty]
            f = do
              br <- Get.bytesRead
              if br >= len
                then return []
                else do x  <- getColProperty
                        xs <- f
                        return $ x:xs
            
        getColProperty :: Get ColProperty
        getColProperty = do
          colNum   <- Get.getWord8
          tableNum <- Get.getWord8
          status   <- Get.getWord8
          colName  <- if (status .&. 0x20 /= 0x00) -- [MEMO] DIFFERENT_NAME
                      then Just <$> getText8
                      else return Nothing
          return $ ColProperty colNum tableNum status colName
      
    
    getColMetaDataS :: StateT MetaData Get TokenStream
    getColMetaDataS = do
      cols <- lift Get.getWord16le
      if cols == 0xffff
        then return $ TSColMetaData Nothing
        else do ver <- getVersion
                cmd <- lift $ Just . ColMetaData <$> getColumnDatas ver (fromIntegral cols) 0
                let readers = case cmd of
                      Just (ColMetaData cds) -> map (\(MetaColumnData _ _ ti _ _) -> rowColumnReader ti) cds
                      Nothing -> []
                modify $ \(MetaData v _ mamd _) -> (MetaData v cmd mamd (RowReaders readers))
                return $ TSColMetaData cmd
        where
          getColumnDatas :: Word32 -> Int -> Int -> Get [MetaColumnData]
          getColumnDatas ver max cnt =
            if cnt >= max
              then return []
              else do x  <- getColumnData ver
                      xs <- getColumnDatas ver max (cnt+1)
                      return $ x:xs
                
          getColumnData :: Word32 -> Get MetaColumnData
          getColumnData ver = do
            userType <- getUserType ver
            flags <- Get.getWord16le
            typeInfo <- Data.Binary.get
            maybeTableName <- case typeInfo of
              TIText{}  -> Just <$> getTableName ver
              TINText{} -> Just <$> getTableName ver
              TIImage{} -> Just <$> getTableName ver
              _ -> return Nothing
            col <- getText8
            
            return $ MetaColumnData userType flags typeInfo maybeTableName col



    getDone :: StateT MetaData Get TokenStream
    getDone = do
      ver <- getVersion
      lift $ TSDone <$> getDoneBody ver
          
    getDoneInProc :: StateT MetaData Get TokenStream
    getDoneInProc = do
      ver <- getVersion
      lift $ TSDoneInProc <$> getDoneBody ver
          
    getDoneProc :: StateT MetaData Get TokenStream
    getDoneProc = do
      ver <- getVersion
      lift $ TSDoneProc <$> getDoneBody ver
          

    getEnvChange :: Get TokenStream
    getEnvChange = do
      slen <- Get.getWord16le
      body <- Get.getLazyByteString (fromIntegral slen)
      case Get.runGetOrFail envChangeBody body of
        Left (_,_,err) -> fail $ "getEnvChange: " <> err
        Right (_,_,x) -> return x
      where
        -- [MS-TDS 2.2.7.9] ENVCHANGE
        envChangeBody :: Get TokenStream
        envChangeBody = do
          envCode <- Get.getWord8
          (new,old) <- case envCode of
            _ | envCode `elem` [1,2,3,4,5,6,13,19] -> -- B_VARCHAR (length in characters)
                  (,) <$> getBVarChar <*> getBVarChar
            15 -> -- L_VARBYTE, 0x00
                  (,) <$> (Get.getWord32le >>= getByteString) <*> getBVarByte
            20 -> -- routing: USHORT length + data, 0x0000
                  (,) <$> (Get.getWord16le >>= getByteString) <*> (Get.getWord16le >>= getByteString)
            _ | envCode <= 18 -> -- B_VARBYTE
                  (,) <$> getBVarByte <*> getBVarByte
            _ -> (\bs -> (LB.toStrict bs, mempty)) <$> Get.getRemainingLazyByteString
          return $ TSEnvChange envCode new old

        getBVarChar = Get.getWord8 >>= \len -> getByteString ((fromIntegral len :: Int) * 2)
        getBVarByte = Get.getWord8 >>= getByteString


    getError :: StateT MetaData Get TokenStream
    getError = getVersion >>= \ver -> lift (TSError <$> getInfoBody ver)


    getInfo :: StateT MetaData Get TokenStream
    getInfo = getVersion >>= \ver -> lift (TSInfo <$> getInfoBody ver)

    -- the server talks the version in LOGINACK from here on
    getLoginAckS :: StateT MetaData Get TokenStream
    getLoginAckS = do
      x <- lift getLoginAck
      case x of
        TSLoginAck _ ver _ _ -> modify $ \(MetaData _ cmd amd rr) -> MetaData ver cmd amd rr
        _ -> return ()
      return x


    getLoginAck :: Get TokenStream
    getLoginAck = do
      slen  <- Get.getWord16le
      interface <- Get.getWord8
      tdsVer <- Get.getWord32be
      serverLen <- Get.getWord8
      bserver <- getByteString $ (fromIntegral serverLen :: Int) * 2
      let
        bserver' = B.take (B.length bserver -4) bserver
        server   = T.decodeUtf16LE bserver'
      servVer <- Get.getWord32be
      return $ TSLoginAck interface tdsVer server servVer


    -- [TODO] find SQL statement that generates this type of packet, test
    getOffset :: Get TokenStream
    getOffset = do
      ofs <- Offset <$> Get.getWord16le <*> Get.getWord16le
      return $ TSOffset ofs

    getOrder :: Get TokenStream
    getOrder = do
      len <- Get.getWord16le
      nums <- mapM (\_ -> Get.getWord16le) [1..(div len  2)]
      return $ TSOrder nums

    getReturnStatus :: Get TokenStream
    getReturnStatus = do
      val <- Get.getInt32le
      return $ TSReturnStatus val

    getReturnValue :: StateT MetaData Get TokenStream
    getReturnValue = do
      ver <- getVersion
      lift $ do
        po <- Get.getWord16le
        pn <- getText8
        st <- Get.getWord8
        ut <- getUserType ver
        fl <- Get.getWord16le
        ti <- Data.Binary.get
        vl <- getRawBytes ti
        return $ TSReturnValue $ ReturnValue po pn st ut fl ti vl


    getRowS :: StateT MetaData Get TokenStream
    getRowS = do
      readers <- currentReaders "ROW"
      datas <- lift $ sequence readers
      return $ TSRow datas

    -- | NBCROW: a null bitmap followed by the non-null values. Returned as 'TSRow'.
    getNbcRowS :: StateT MetaData Get TokenStream
    getNbcRowS = do
      colDatas <- currentColumns "NBCROW"
      readers <- currentReaders "NBCROW"
      let n = length colDatas
      bitmap <- lift $ Get.getByteString ((n + 7) `div` 8)
      let isNull i = (B.index bitmap (i `div` 8) `shift` negate (i `mod` 8)) .&. 1 == 1
      datas <- lift $ mapM (\(i, MetaColumnData _ _ ti _ _, rd) ->
                              if isNull i then return (nullColumn ti) else rd)
                           (zip3 [0..] colDatas readers)
      return $ TSRow datas
        where
          nullColumn ti = case ti of
            TIText{}  -> RCDLarge Nothing Nothing Nothing
            TINText{} -> RCDLarge Nothing Nothing Nothing
            TIImage{} -> RCDLarge Nothing Nothing Nothing
            _ -> RCDOrdinal Nothing

    currentReaders :: String -> StateT MetaData Get [Get RowColumnData]
    currentReaders tn = do
      MetaData _ mcmd _ (RowReaders rs) <- Control.Monad.State.get
      case mcmd of
        Just _ -> return rs
        Nothing -> fail $ "getTokenStreamS: " <> tn <> " without COLMETADATA"

    currentColumns :: String -> StateT MetaData Get [MetaColumnData]
    currentColumns tn = do
      mcmd <- (\(MetaData _ mcmd _ _) -> mcmd) <$> Control.Monad.State.get
      case mcmd of
        Just (ColMetaData cds) -> return cds
        Nothing -> fail $ "getTokenStreamS: " <> tn <> " without COLMETADATA"

    -- [TODO] find SQL statement that generates this type of packet, test
    getSSPI :: Get TokenStream
    getSSPI = do
      len <- Get.getWord16le
      bs <- getByteString len
      return $ TSSSPI bs
    
    getTabName :: Get TokenStream
    getTabName = do
      len <- fromIntegral <$> Get.getWord16le
      bs  <- Get.getLazyByteString len
      return $ TSTabName $ Get.runGet (getAllTableNames len) bs
      where
        getAllTableNames :: Int64 -> Get [[T.Text]]
        getAllTableNames len = f
          where
            f :: Get [[T.Text]]
            f = do
              br <- Get.bytesRead
              if br >= len
                then return []
                else do x <- getTableName
                        xs <-f
                        return $ x:xs

        getTableName :: Get [T.Text]
        getTableName = do
          numParts <- fromIntegral <$> Get.getWord8
          names <- mapM (\_ -> getText16 ) [1..numParts]
          return names
          
          
          

      
      
    getFeatureExtAck :: Get TokenStream
    getFeatureExtAck = TSFeatureExtAck <$> f
      where
        f = do
          fid <- Get.getWord8
          if fid == 0xff
            then return []
            else do len <- Get.getWord32le
                    dat <- getByteString len
                    ((fid, dat) :) <$> f

    getFedAuthInfo :: Get TokenStream
    getFedAuthInfo = do
      len <- Get.getWord32le
      body <- getByteString len
      case Get.runGetOrFail (infos body) (LB.fromStrict body) of
        Left (_,_,err) -> fail $ "getFedAuthInfo: " <> err
        Right (_,_,x) -> return $ TSFedAuthInfo x
      where
        infos body = do
          cnt <- Get.getWord32le
          mapM (\_ -> do
                   iid <- Get.getWord8
                   dlen <- Get.getWord32le
                   offs <- Get.getWord32le
                   let dat = B.take (fromIntegral dlen) $ B.drop (fromIntegral offs) body
                   return (iid, T.decodeUtf16LE dat)
               ) [1..cnt]

    getSessionState :: Get TokenStream
    getSessionState = do
      len <- Get.getWord32le
      TSSessionState <$> getByteString len

    getOther :: Word8 -> Get TokenStream
    getOther pt = do
      case pt of
        0xae ->
          -- FEATUREEXTACK
          -- [MEMO] introduced in TDS 7.4
          fail "getTokenStreamS.getOther: packet type FEATUREEXTACK not supportd"
        0xee ->
          -- FEDAUTHINFO
          -- [MEMO] introduced in TDS 7.4
          fail "getTokenStreamS.getOther: packet type FEDAUTHINFO not supportd"
        0xd2 ->
          -- NBCROW
          -- [MEMO] introduced in TDS 7.3.B
          fail "getTokenStreamS.getOther: packet type NBCROW not supported"
        0xe4 ->
          -- SESSIONSTATE
          -- [MEMO] introduced in TDS 7.4
          fail "getTokenStreamS.getOther: packet type SESSIONSTATE not supportd"
        0x01 ->
          -- TVP ROW
          -- https://msdn.microsoft.com/en-us/library/dd304813.aspx
          -- [MEMO] not here ?
          -- [MEMO] introduced in TDS 7.3 ?
          fail "getTokenStreamS.getOther: packet type TVP ROW not supported"
        _ -> fail "getTokenStreamS.getOther: invalid packet type"


          



-- | The reader of a column of a ROW, for its type. Made once for each
-- COLMETADATA: the case on the type is not repeated for every row.
rowColumnReader :: TypeInfo -> Get RowColumnData
rowColumnReader = getColumnData
    where
      getColumnData :: TypeInfo -> Get RowColumnData
      getColumnData ti = do
        case ti of
          TIText{}  -> getCDLarge ti
          TINText{} -> getCDLarge ti
          TIImage{} -> getCDLarge ti
          _ -> RCDOrdinal <$> getRawBytes ti

      getCDLarge :: TypeInfo -> Get RowColumnData
      getCDLarge ti = do
        len <- Get.getWord8
        if len == 0
          then do
            -- [MEMO] should read 32bit ?
            case ti of
              TIText{}  -> return $ RCDLarge Nothing Nothing Nothing
              TINText{} -> return $ RCDLarge Nothing Nothing Nothing
              TIImage{} -> return $ RCDLarge Nothing Nothing Nothing
              _ -> fail "getTokenStreamS.getRowS: unexpected large data type"
          else do tp <- getByteString len
                  ts <- Get.getWord64le
                  dt <- getRawBytes ti
                  return $ RCDLarge (Just tp) (Just ts) dt


getTokenStreamsS :: StateT MetaData Get [TokenStream]
getTokenStreamsS = f
  where
    f :: StateT MetaData Get [TokenStream]
    f = do
      x <- getTokenStreamS
      if final x
        then return $ x : []
        else do xs <- f
                return $ x : xs

    final :: TokenStream -> Bool
    final (TSDone (Done st _ _))       = not $ containsMoreBit st
    final (TSDoneInProc (Done st _ _)) = not $ containsMoreBit st
    final (TSDoneProc (Done st _ _))   = not $ containsMoreBit st
    final _ = False

    containsMoreBit :: Word16 -> Bool
    containsMoreBit st = st .&. 0x01 == 0x01 -- [MEMO] 0x1 more bit



newtype TokenStreams = TokenStreams [TokenStream]
                     deriving (Show)



-- | Parse token streams of TDS 7.1 (the version 'Database.Tds.Message.Client.tdsVersion' requests)
getTokenStreams :: Get TokenStreams
getTokenStreams = getTokenStreamsWith 0x71000001


putTokenStreams :: TokenStreams -> Put
putTokenStreams = undefined -- [TODO] implement put function



instance Binary TokenStreams where
  put = putTokenStreams
  get = getTokenStreams




getByteString :: Integral a => a -> Get B.ByteString
getByteString len = Get.getByteString $ fromIntegral len

getText :: Integral a => a -> Get T.Text
getText len = T.decodeUtf16LE <$> getByteString len

getText8 :: Get T.Text
getText8 = Get.getWord8 >>= \len -> getText $ (fromIntegral len :: Int) * 2

getText16 :: Get T.Text
getText16 = Get.getWord16le >>= \len -> getText $ (fromIntegral len :: Int) * 2




getVersion :: StateT MetaData Get Word32
getVersion = (\(MetaData v _ _ _) -> v) <$> Control.Monad.State.get

getUserType :: Word32 -> Get Word32
getUserType ver | isTds72 ver = Get.getWord32le
                | otherwise   = fromIntegral <$> Get.getWord16le

getDoneBody :: Word32 -> Get Done
getDoneBody ver = do
  status <- Get.getWord16le
  curCmd <- Get.getWord16le
  rowCount <- if isTds72 ver
              then fromIntegral <$> Get.getWord64le
              else fromIntegral <$> Get.getInt32le
  return $ Done status curCmd rowCount

getInfoBody :: Word32 -> Get Info
getInfoBody ver = do
  _len <- Get.getWord16le
  number <- Get.getInt32le
  state <- Get.getWord8
  mclass <- Get.getWord8
  message <- getText16
  server <- getText8
  process <- getText8
  line <- if isTds72 ver
          then Get.getInt32le
          else fromIntegral <$> Get.getWord16le
  return $ Info number state mclass message server process line


-- | Parse the token streams of a server response sent with the given TDS
-- version (LOGINACK changes the version for the rest of the response).
getTokenStreamsWith :: Word32 -> Get TokenStreams
getTokenStreamsWith ver =
  TokenStreams <$> evalStateT getTokenStreamsS (MetaData ver Nothing Nothing (RowReaders []))


-- | State of an incremental token parser: the TDS version and the last
-- COLMETADATA (needed to read rows).
newtype TokenParserState = TokenParserState MetaData

-- | The state at the start of a response, for the given TDS version.
tokenParserState :: Word32 -> TokenParserState
tokenParserState ver = TokenParserState (MetaData ver Nothing Nothing (RowReaders []))

-- | Read one token. Use it to process a response token by token (for
-- example rows as they arrive) instead of reading the whole response with
-- 'getTokenStreamsWith'.
getTokenStream :: TokenParserState -> Get (TokenStream, TokenParserState)
getTokenStream (TokenParserState m) = fmap TokenParserState <$> runStateT getTokenStreamS m


-- | The new value of a routing ENVCHANGE (type 20): (port, alternate server).
routingInfo :: ECNewValue -> Maybe (Word16, T.Text)
routingInfo bs = case Get.runGetOrFail f (LB.fromStrict bs) of
  Right (_,_,x) -> Just x
  Left _ -> Nothing
  where
    f = do
      protocol <- Get.getWord8
      if protocol /= 0 then fail "routingInfo: unknown protocol" else return ()
      port <- Get.getWord16le
      server <- getText16
      return (port, server)


-- | Table name of a text / ntext / image column: a single US_VARCHAR before
-- TDS 7.2, a multi-part name (NumParts + US_VARCHARs) since TDS 7.2.
-- The parts are joined with ".".
getTableName :: Word32 -> Get T.Text
getTableName ver
  | isTds72 ver = do
      n <- Get.getWord8
      T.intercalate (T.pack ".") <$> mapM (const getText16) [1..n]
  | otherwise = getText16
