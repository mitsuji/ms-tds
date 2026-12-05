module TransportSpec (spec) where

import Control.Exception (bracket)
import qualified Data.ByteString as B
import qualified Network.Socket as S
import Network.Socket.ByteString (sendAll)
import qualified Network.TLS as TLS
import Test.Hspec

import Database.Tds.Transport (newWrappedBackend, recvExactly)


-- | A TDS packet: type, status EOM, length, SPID 0, packet ID, window 0.
packetWithId :: Int -> Int -> B.ByteString -> B.ByteString
packetWithId t pid body = B.pack [fromIntegral t, 0x01, fromIntegral (len `div` 256), fromIntegral (len `mod` 256), 0, 0, fromIntegral pid, 0] <> body
  where len = B.length body + 8

packet :: Int -> B.ByteString -> B.ByteString
packet t = packetWithId t 1

withPair :: ((S.Socket, S.Socket) -> IO a) -> IO a
withPair = bracket (S.socketPair S.AF_UNIX S.Stream S.defaultProtocol)
                   (\(a, b) -> S.close a >> S.close b)

-- a TLS handshake record (ServerHello-like) and an application data record
handshakeRecord, appRecord :: B.ByteString
handshakeRecord = B.pack [0x16, 0x03, 0x03, 0x00, 0x04, 0x02, 0x00, 0x00, 0x00]
appRecord = B.pack [0x17, 0x03, 0x03, 0x00, 0x02, 0xab, 0xcd]

spec :: Spec
spec = describe "newWrappedBackend" $ do
  it "unwraps handshake records in PRELOGIN packets (0x12)" $ withPair $ \(client, server) -> do
    be <- newWrappedBackend client
    sendAll server $ packet 0x12 handshakeRecord
    r <- TLS.backendRecv be (B.length handshakeRecord)
    r `shouldBe` handshakeRecord

  it "unwraps handshake records in TABULAR RESULT packets (0x04) of older servers" $ withPair $ \(client, server) -> do
    be <- newWrappedBackend client
    let (a, b) = B.splitAt 3 handshakeRecord
    sendAll server $ packet 0x04 a <> packet 0x04 b
    r <- TLS.backendRecv be (B.length handshakeRecord)
    r `shouldBe` handshakeRecord

  it "reads raw TLS records after the handshake" $ withPair $ \(client, server) -> do
    be <- newWrappedBackend client
    sendAll server $ packet 0x04 handshakeRecord <> appRecord
    r1 <- TLS.backendRecv be (B.length handshakeRecord)
    r2 <- TLS.backendRecv be (B.length appRecord)
    (r1, r2) `shouldBe` (handshakeRecord, appRecord)

  it "sends a handshake flight in one PRELOGIN packet, application data as it is" $ withPair $ \(client, server) -> do
    be <- newWrappedBackend client
    TLS.backendSend be handshakeRecord
    TLS.backendSend be handshakeRecord
    sendAll server $ packet 0x12 handshakeRecord
    _ <- TLS.backendRecv be (B.length handshakeRecord)   -- flushes the flight
    TLS.backendSend be appRecord
    let flight = packetWithId 0x12 0 (handshakeRecord <> handshakeRecord)
    r <- recvExactly server (B.length flight + B.length appRecord)
    r `shouldBe` flight <> appRecord
