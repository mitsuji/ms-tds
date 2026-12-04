{-# LANGUAGE CPP #-}

-- | TLS over a TDS connection.
--
-- In TDS 7.x the TLS handshake records are carried inside TDS PRELOGIN
-- packets (type 0x12). Once the handshake has finished, TLS records are sent
-- and received on the socket as they are. Servers of the TDS 7.0 / 7.1 era may
-- answer the handshake in TABULAR RESULT packets (type 0x04); they are
-- accepted as well.
--
-- [\[MS-TDS\] 3.2.5.2 Sent TLS/SSL Negotiation Packet State](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/d62e225b-d865-4ccc-8f73-de1ef49e30d4)
module Database.Tds.Transport ( contextNew
                              , contextNewWith
                              , contextNewStrict
                              , clientParamsValidating
                              , clientParamsValidatingWithCA
                              , clientParamsTrustServerCertificate
                              , recvExactly
                              , newWrappedBackend
                              ) where

import Control.Exception (throwIO, ErrorCall(..))
import Control.Monad (when, unless)
import Data.IORef

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Builder as BB

import Network.Socket (Socket)
import Network.Socket.ByteString (recv, sendAll)

import Data.Binary (decode, encode)

import qualified Network.TLS as TLS
import Network.TLS (ClientParams(..), Supported(..), Shared(..), ValidationCache(..), ValidationCacheResult(..))
import Network.TLS.Extra.Cipher (ciphersuite_default)
import System.X509 (getSystemCertificateStore)
import Data.X509.CertificateStore (makeCertificateStore)
import Data.X509.File (readSignedObject)
#if !MIN_VERSION_tls(2,0,0)
import Data.Default.Class (def)
#endif

import Database.Tds.Message.Header


-- | TLS context for the legacy \"encrypt the login packet only\" mode.
--
-- The server certificate is NOT validated (kept for compatibility with older
-- versions of this library). New code should use 'contextNewWith' together
-- with 'clientParamsValidating'.
contextNew :: Socket -> String -> IO TLS.Context
contextNew sock host = contextNewWith sock (clientParamsTrustServerCertificate host)


-- | TLS context for TDS 7.x: handshake records are wrapped in PRELOGIN
-- packets, application data records are sent as they are.
--
-- Only TLS 1.2 can be negotiated in this mode (SQL Server does not support
-- TLS 1.3 inside PRELOGIN packets), so TLS 1.3 is removed from the
-- supported versions.
contextNewWith :: Socket -> ClientParams -> IO TLS.Context
contextNewWith sock params = do
  backend <- newWrappedBackend sock
  TLS.contextNew backend (onlyTls12 params)
  where
    onlyTls12 p = p { clientSupported = (clientSupported p) { supportedVersions = [TLS.TLS12] } }


-- | TLS context for TDS 8.0 (strict encryption): TLS is negotiated directly on
-- the socket before PRELOGIN.
contextNewStrict :: Socket -> ClientParams -> IO TLS.Context
contextNewStrict sock params = TLS.contextNew (rawBackend sock) params


-- | Client parameters that validate the server certificate against the system
-- certificate store.
--
-- The first argument is the host name used for SNI; the second, if given, is
-- the name expected in the certificate (@HostNameInCertificate@).
clientParamsValidating :: String -> Maybe String -> IO ClientParams
clientParamsValidating host mCertHost = do
  store <- getSystemCertificateStore
  let p = TLS.defaultParamsClient host mempty
  return p { clientServerIdentification = (maybe host id mCertHost, mempty)
           , clientSupported = supported
           , clientShared = (clientShared p) { sharedCAStore = store }
           }

-- | Like 'clientParamsValidating', but also trusts the CA certificates in the
-- given PEM files (e.g. a private CA).
clientParamsValidatingWithCA :: [FilePath] -> String -> Maybe String -> IO ClientParams
clientParamsValidatingWithCA files host mCertHost = do
  p <- clientParamsValidating host mCertHost
  extra <- makeCertificateStore . concat <$> mapM readSignedObject files
  let shared = clientShared p
  return p { clientShared = shared { sharedCAStore = sharedCAStore shared <> extra } }

-- | Client parameters that accept any server certificate
-- (@TrustServerCertificate=true@). The connection is encrypted but is not
-- protected against man-in-the-middle attacks.
clientParamsTrustServerCertificate :: String -> ClientParams
clientParamsTrustServerCertificate host =
  let p = TLS.defaultParamsClient host mempty
  in p { clientSupported = supported
       , clientShared = (clientShared p) { sharedValidationCache = trustAll }
       }
  where
    trustAll = ValidationCache (\_ _ _ -> return ValidationCachePass) (\_ _ _ -> return ())

supported :: Supported
supported =
#if MIN_VERSION_tls(2,0,0)
  TLS.defaultSupported
#else
  def
#endif
    { supportedVersions = [TLS.TLS13, TLS.TLS12]
    , supportedCiphers = ciphersuite_default
    }


-- | Receive exactly @n@ bytes from the socket.
recvExactly :: Socket -> Int -> IO B.ByteString
recvExactly sock n = go n []
  where
    go 0 acc = return $ B.concat (reverse acc)
    go m acc = do
      bs <- recv sock m
      when (B.null bs) $ throwIO $ ErrorCall "recvExactly: connection closed by the server"
      go (m - B.length bs) (bs:acc)


rawBackend :: Socket -> TLS.Backend
rawBackend sock = TLS.Backend { TLS.backendFlush = return ()
                              , TLS.backendClose = return ()
                              , TLS.backendSend  = sendAll sock
                              , TLS.backendRecv  = recvExactly sock
                              }


data RecvMode = Wrapped | Raw
              deriving (Eq)

-- | Handshake records are buffered and sent in one PRELOGIN packet right
-- before the client starts to wait for the server (SQL Server expects a
-- whole flight, e.g. ClientKeyExchange + ChangeCipherSpec + Finished, in one
-- packet). An application data record (content type 0x17) is sent as it is.
--
-- On the receiving side, a TDS PRELOGIN packet (0x12) or TABULAR RESULT
-- packet (0x04, older servers) is unwrapped, anything else is a raw TLS record
-- (content types 0x14 - 0x17).
--
-- 'contextNewWith' uses this backend; it is exported for tests and for
-- building a TLS context with other parameters.
newWrappedBackend :: Socket -> IO TLS.Backend
newWrappedBackend sock = do
  sendBuf  <- newIORef mempty
  recvBuf  <- newIORef B.empty
  recvMode <- newIORef Wrapped
  let
    flushSend = do
      buf <- LB.toStrict . BB.toLazyByteString <$> readIORef sendBuf
      unless (B.null buf) $ do
        writeIORef sendBuf mempty
        sendAll sock $ LB.toStrict $ wrap buf

    send bs
      | not (B.null bs) && B.head bs == 0x17 = flushSend >> sendAll sock bs
      | otherwise = modifyIORef' sendBuf (<> BB.byteString bs)

    fill = do
      mode <- readIORef recvMode
      case mode of
        Raw -> recv sock 16384 >>= \bs -> do
          when (B.null bs) $ throwIO $ ErrorCall "TLS: connection closed by the server"
          modifyIORef' recvBuf (<> bs)
        Wrapped -> do
          b0 <- recvExactly sock 1
          if B.head b0 == 0x12 || B.head b0 == 0x04
            then do
              rest <- recvExactly sock (headerLength - 1)
              let Header _ _ len _ _ _ = decode (LB.fromStrict (b0 <> rest))
              when (fromIntegral len < (headerLength :: Int)) $
                throwIO $ ErrorCall "TLS: invalid PRELOGIN packet length"
              body <- recvExactly sock (fromIntegral len - headerLength)
              modifyIORef' recvBuf (<> body)
            else do
              writeIORef recvMode Raw
              modifyIORef' recvBuf (<> b0)

    recvN n = do
      flushSend
      let loop = do
            buf <- readIORef recvBuf
            if B.length buf >= n
              then do
                let (x, rest) = B.splitAt n buf
                writeIORef recvBuf rest
                return x
              else fill >> loop
      loop

  return TLS.Backend { TLS.backendFlush = return ()
                     , TLS.backendClose = return ()
                     , TLS.backendSend  = send
                     , TLS.backendRecv  = recvN
                     }
  where
    -- [MEMO] a handshake flight is far smaller than the 4096 byte default packet size
    wrap :: B.ByteString -> LB.ByteString
    wrap bs = encode (Header 0x12 1 (fromIntegral $ B.length bs + headerLength) 0 0 0) <> LB.fromStrict bs
