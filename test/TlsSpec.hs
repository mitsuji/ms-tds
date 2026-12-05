{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | TLS handshakes over a socket pair against a TLS server with a test
-- certificate (test/data: a CA and a server certificate for "localhost").
-- The server wraps its handshake in PRELOGIN packets like SQL Server.
module TlsSpec (spec, withTlsServer, serverParams) where

import Test.Hspec

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (SomeException, bracket, try)
import qualified Data.ByteString.Lazy as LB
import qualified Network.Socket as S
import qualified Network.TLS as TLS
import Network.TLS.Extra.Cipher (ciphersuite_default)
#if !MIN_VERSION_tls(2,0,0)
import Data.Default.Class (def)
#endif

import Database.Tds.Transport


serverParams :: IO TLS.ServerParams
serverParams = do
  Right cred <- TLS.credentialLoadX509 "test/data/server.pem" "test/data/server.key"
  return defaultServer
    { TLS.serverShared = (TLS.serverShared defaultServer) { TLS.sharedCredentials = TLS.Credentials [cred] }
    , TLS.serverSupported = (TLS.serverSupported defaultServer)
        { TLS.supportedVersions = [TLS.TLS13, TLS.TLS12], TLS.supportedCiphers = ciphersuite_default }
    }
  where
#if MIN_VERSION_tls(2,0,0)
    defaultServer = TLS.defaultParamsServer
#else
    defaultServer = def
#endif

-- | Run a TLS server on one end of a socket pair (wrapped in PRELOGIN
-- packets, or directly for TDS 8.0) and give the other end to the client.
-- The server answers "pong" to "ping". Returns the client's result and
-- whether the server completed the exchange.
withTlsServer :: Bool -> (S.Socket -> IO a) -> IO (Either SomeException a, Bool)
withTlsServer strict client =
  bracket (S.socketPair S.AF_UNIX S.Stream S.defaultProtocol) (\(a, b) -> S.close a >> S.close b) $ \(c, s) -> do
    done <- newEmptyMVar
    params <- serverParams
    _ <- forkIO $ do
      r <- try $ do
        ctx <- if strict then TLS.contextNew s params
                         else newWrappedBackend s >>= \be -> TLS.contextNew be params
        TLS.handshake ctx
        msg <- TLS.recvData ctx
        if msg == "ping" then TLS.sendData ctx "pong" >> return True else return False
      putMVar done (either (\(_ :: SomeException) -> False) id r)
    r <- try (client c)
    ok <- case r of
      Right _ -> takeMVar done
      Left _ -> S.close c >> return False
    return (r, ok)

pingPong :: TLS.Context -> IO LB.ByteString
pingPong ctx = do
  TLS.handshake ctx
  TLS.sendData ctx "ping"
  LB.fromStrict <$> TLS.recvData ctx

isRight :: Either a b -> Bool
isRight = either (const False) (const True)


spec :: Spec
spec = do
  it "completes a TLS 1.2 handshake wrapped in PRELOGIN packets (TDS 7.x)" $ do
    (r, ok) <- withTlsServer False $ \sock -> do
      ctx <- contextNewWith sock (clientParamsTrustServerCertificate "localhost")
      pong <- pingPong ctx
      Just v <- TLS.contextGetInformation ctx >>= return . fmap TLS.infoVersion
      return (pong, v)
    fmap (\(p, v) -> (p, show v)) (either (Left . show) Right r) `shouldBe` Right ("pong", show TLS.TLS12)
    ok `shouldBe` True
  it "keeps the legacy contextNew (no certificate validation)" $ do
    (r, ok) <- withTlsServer False $ \sock -> contextNew sock "localhost" >>= pingPong
    either (Left . show) Right r `shouldBe` Right "pong"
    ok `shouldBe` True
  it "rejects a certificate of an unknown CA when validating" $ do
    (r, _) <- withTlsServer False $ \sock -> clientParamsValidating "localhost" Nothing >>= contextNewWith sock >>= pingPong
    isRight r `shouldBe` False
  it "completes a TLS handshake before PRELOGIN (TDS 8.0 strict)" $ do
    (r, ok) <- withTlsServer True $ \sock -> contextNewStrict sock (clientParamsTrustServerCertificate "localhost") >>= pingPong
    either (Left . show) Right r `shouldBe` Right "pong"
    ok `shouldBe` True
  it "accepts a certificate issued by a trusted private CA" $ do
    (r, ok) <- withTlsServer False $ \sock -> clientParamsValidatingWithCA ["test/data/ca.pem"] "localhost" Nothing >>= contextNewWith sock >>= pingPong
    either (Left . show) Right r `shouldBe` Right "pong"
    ok `shouldBe` True
  it "checks the name in the certificate (HostNameInCertificate)" $ do
    (r, _) <- withTlsServer False $ \sock -> clientParamsValidatingWithCA ["test/data/ca.pem"] "localhost" (Just "other.example") >>= contextNewWith sock >>= pingPong
    isRight r `shouldBe` False
    (r', _) <- withTlsServer False $ \sock -> clientParamsValidatingWithCA ["test/data/ca.pem"] "127.0.0.1" (Just "localhost") >>= contextNewWith sock >>= pingPong
    either (Left . show) Right r' `shouldBe` Right "pong"
  it "validates the certificate with TDS 8.0 strict encryption (TLS 1.3)" $ do
    (r, ok) <- withTlsServer True $ \sock -> do
      ctx <- clientParamsValidatingWithCA ["test/data/ca.pem"] "localhost" Nothing >>= contextNewStrict sock
      pong <- pingPong ctx
      Just v <- fmap TLS.infoVersion <$> TLS.contextGetInformation ctx
      return (pong, show v)
    either (Left . show) Right r `shouldBe` Right ("pong", show TLS.TLS13)
    ok `shouldBe` True
