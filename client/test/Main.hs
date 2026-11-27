{-# LANGUAGE TemplateHaskell #-}

module Main (main, EchoClient (..)) where

import Control.Exception (try)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef)
import Data.ProtoLens (defMessage, encodeMessage)
import Hedgehog (Group (..), Property, checkParallel, property, withTests, (===))
import Peculiar.Rpc.Client qualified as Rpc
import Peculiar.Rpc.Client.Call (Call (..), unary)
import Peculiar.Rpc.Client.Exchange (Exchange (..), Exchanger (..))
import Peculiar.Rpc.Core.Client (Protocol (..))
import Peculiar.Rpc.Core.Frame (Frame (..), Kind (..), encodeStrict)
import Peculiar.Rpc.Json (defaultParsing, wellKnown)
import Proto.Peculiar.Test.V1.Echo
import System.Exit (exitFailure)

Rpc.deriveClient ''Echo

main :: IO ()
main = do
  passed <-
    checkParallel
      ( Group
          "Client"
          [ ("a derived client reports a closed port as UNAVAILABLE", withTests 1 closedPort)
          , ("a failed response's body past the receive limit is refused", withTests 1 (served Rpc.ResourceExhausted 503 (replicate 100 (BS.replicate 1000 120))))
          , ("a gRPC response carrying a frame that is not a message is refused", withTests 1 (served Rpc.Internal 200 [encodeStrict (Frame GrpcWebTrailers False "grpc-status: 0\r\n")]))
          , ("a unary response with a second message is refused when it arrives", withTests 1 (served Rpc.Unimplemented 200 (replicate 2 (encodeStrict (Frame Message False (encodeMessage (defMessage :: SayResponse)))))))
          ]
      )
  unless passed exitFailure

closedPort :: Property
closedPort = property do
  outcome <- liftIO $ try @Rpc.RpcError $ Rpc.withNativeClient Rpc.Plaintext "127.0.0.1" 1 \transport ->
    (Rpc.client Rpc.defaultOptions transport :: EchoClient).say defMessage
  either (\failure -> failure.status.code) (const Rpc.Ok) outcome === Rpc.Unavailable

served :: Rpc.Code -> Int -> [BS.ByteString] -> Property
served expected status chunks = property do
  outcome <- liftIO do
    remaining <- newIORef chunks
    let take' = atomicModifyIORef' remaining \case
          [] -> ([], BS.empty)
          chunk : rest -> (rest, chunk)
        call =
          Call
            { exchanger = Exchanger \_ respond -> respond Exchange{status, headers = [("content-type", "application/grpc")], next = take', trailers = pure [("grpc-status", "0")]}
            , protocol = Grpc
            , path = "/peculiar.test.v1.Echo/Say"
            , timeout = Nothing
            , deadlines = Nothing
            , codec = Rpc.Proto
            , parsing = defaultParsing wellKnown
            , metadata = mempty
            , compression = Nothing
            , compressAbove = 1024
            , cacheable = False
            , heard = const (pure ())
            , trailed = const (pure ())
            , receiveLimit = Just 1000
            }
    try @Rpc.RpcError (unary call (defMessage :: SayRequest) :: IO SayResponse)
  either (\failure -> failure.status.code) (const Rpc.Ok) outcome === expected
