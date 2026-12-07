module Test.Peculiar.Rpc.Stalled (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, orElse, readTVar, readTVarIO, registerDelay, writeTVar)
import Control.Exception (bracket, finally)
import Control.Monad.IO.Class (liftIO)
import Data.Bits (shift)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.ProtoLens (defMessage, encodeMessage)
import Data.ProtoLens.Labels ()
import Data.Word (Word32, Word8)
import Hedgehog (Group (..), Property, annotateShow, assert, property, withTests, (===))
import Lens.Family2 ((&), (.~), (^.))
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as SocketBS
import Peculiar.Rpc qualified as Rpc
import Peculiar.Rpc.Core.Frame (encodeStrict, message)
import Proto.Peculiar.Test.V1.Echo (CountRequest)
import Test.Peculiar.Rpc.Echo (EchoServer (..), echo)

tests :: Group
tests =
  Group
    "Stalled"
    [ ("a stream whose client stops reading holds its handler back, and a reset releases it", withTests 1 (released resetting))
    , ("a stream whose client goes away releases its handler", withTests 1 (released Socket.close))
    ]

data Progress = Progress
  { sent :: TVar Int
  , ended :: TVar Bool
  }

upto :: Int
upto = 1000000

released :: (Socket.Socket -> IO ()) -> Property
released leave = property do
  (early, later, done) <- liftIO do
    progress <- Progress <$> newTVarIO 0 <*> newTVarIO False
    serving progress \port -> bracket (connect port) Socket.close \socket -> do
      SocketBS.sendAll socket opening
      early <- settled progress.sent
      threadDelay 2000000
      later <- readTVarIO progress.sent
      leave socket
      timer <- registerDelay 5000000
      atomically ((readTVar progress.ended >>= check) `orElse` (readTVar timer >>= check))
      done <- readTVarIO progress.ended
      pure (early, later, done)
  annotateShow (early, later)
  assert (later * 10 < upto)
  later === early
  done === True

{- | The count once it has stopped moving: unchanged across a whole second,
read every quarter second, for at most twenty seconds. A loaded machine
fills the stream's window slowly, so a fixed wait can read the count while
the handler is still sending into a window that has room.
-}
settled :: TVar Int -> IO Int
settled count = go (80 :: Int) (-1) (0 :: Int)
 where
  go left before steady = do
    threadDelay 250000
    now <- readTVarIO count
    let steady' = if now == before then steady + 1 else 0
    if steady' >= 4 || left <= 0 then pure now else go (left - 1) now steady'

serving :: Progress -> (Int -> IO a) -> IO a
serving progress use = do
  bound <- newEmptyMVar
  stop <- newEmptyMVar
  let quiet = Rpc.defaultCalls{Rpc.report = const (pure ())}
      settings = Rpc.defaultSettings{Rpc.port = 0, Rpc.onListening = putMVar bound, Rpc.stopWhen = readMVar stop, Rpc.grace = Rpc.seconds 1, Rpc.calls = quiet}
      counting _ request send =
        for_ [1 .. request ^. #upto] (\n -> send (defMessage & #n .~ n) *> atomically (modifyTVar' progress.sent (+ 1)))
          `finally` atomically (writeTVar progress.ended True)
  withAsync (Rpc.serveEndpoints settings [Rpc.endpoint echo{count = counting}]) \_ ->
    (takeMVar bound >>= use) `finally` putMVar stop ()

resetting :: Socket.Socket -> IO ()
resetting socket = SocketBS.sendAll socket (LBS.toStrict (B.toLazyByteString (frame 3 0 1 (B.word32BE 8))))

connect :: Int -> IO Socket.Socket
connect port = do
  socket <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
  Socket.connect socket (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
  pure socket

opening :: BS.ByteString
opening =
  LBS.toStrict . B.toLazyByteString $
    B.byteString "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"
      <> frame 4 0 0 mempty
      <> frame 1 0x4 1 (B.byteString requestHeaders)
      <> frame 0 0x1 1 (B.byteString requestBody)

requestBody :: BS.ByteString
requestBody = encodeStrict (message (encodeMessage (defMessage & #upto .~ fromIntegral upto :: CountRequest)))

requestHeaders :: BS.ByteString
requestHeaders =
  BS.concat
    [ BS.pack [0x83, 0x86]
    , literal 4 "/peculiar.test.v1.Echo/Count"
    , literal 1 "127.0.0.1"
    , literalNamed "content-type" "application/grpc"
    , literalNamed "te" "trailers"
    ]

literal :: Word8 -> BS.ByteString -> BS.ByteString
literal index value = BS.cons index (counted value)

literalNamed :: BS.ByteString -> BS.ByteString -> BS.ByteString
literalNamed name value = BS.cons 0 (counted name <> counted value)

counted :: BS.ByteString -> BS.ByteString
counted text = BS.cons (fromIntegral (BS.length text)) text

frame :: Word8 -> Word8 -> Word32 -> B.Builder -> B.Builder
frame kind flags stream payload =
  B.word8 (fromIntegral (shift len (-16)))
    <> B.word16BE (fromIntegral len)
    <> B.word8 kind
    <> B.word8 flags
    <> B.word32BE stream
    <> B.lazyByteString body
 where
  body = B.toLazyByteString payload
  len = LBS.length body
