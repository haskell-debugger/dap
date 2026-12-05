-----------------------------------------------------------------------------
-- |
-- Module      :  Main
-- Copyright   :  (C) 2023 haskell-debugger
-- License     :  BSD3-style (see the file LICENSE)
-- Stability   :  experimental
-- Portability :  non-portable
----------------------------------------------------------------------------
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NumericUnderscores  #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings   #-}
----------------------------------------------------------------------------
module Main
  ( main
  ) where
----------------------------------------------------------------------------
import           Control.Monad
import           Control.Concurrent
import           Control.Concurrent.STM
import qualified Data.HashMap.Strict        as H
import           Data.Aeson.Encode.Pretty
import           Data.Aeson.Types
import           Data.Aeson.KeyMap
import           Control.Concurrent.Async
import           Control.Exception
import qualified Data.ByteString.Lazy.Char8 as BL8 ( hPutStr )
import           Network.Simple.TCP         hiding (send)
import           Network.Socket             (socketToHandle)
import           System.IO
import           Data.String.Conversions
import qualified Data.Text as T
import           System.Timeout             ( timeout )
import           Test.Hspec
----------------------------------------------------------------------------
import           DAP.Utils
import           DAP.Types
import           DAP.Adaptor hiding (send)
import           DAP.Event
import           DAP.Server
import           DAP.Response
----------------------------------------------------------------------------
main :: IO ()
main = do
  stoppedSessions <- newTChanIO
  withServer stoppedSessions $ hspec $ do
    describe "Should connect to the mock DAP server from a client" $ do

      it "Should increment sequence number properly" $ do
        withNewClient $ \h -> do
          send h
            [ "command" .= ("initialize" :: String)
            , "seq"     .= (1 :: Int)
            , "type"    .= ("request" :: String)
            ]
          shouldReceive h
            [ "seq"         .= (2 :: Int)
            , "request_seq" .= (1 :: Int)
            ]

      it "Should connect / disconnect 100 clients" $ do
        replicateM_ 100 $
          withNewClient $ \h -> do
            send h
              [ "command" .= ("initialize" :: String)
              , "seq"     .= (1 :: Int)
              , "type"    .= ("request" :: String)
              ]
            shouldReceive h
              [ "seq"         .= (2 :: Int)
              , "request_seq" .= (1 :: Int)
              ]

      it "Should perform req/resp. for initialize and receive initialized event" $ do
          withNewClient $ \h -> do
            send h
              [ "command" .= ("initialize" :: String)
              , "seq"     .= (1 :: Int)
              , "type"    .= ("request" :: String)
              ]
            shouldReceive h
              [ "seq"         .= (2 :: Int)
              , "request_seq" .= (1 :: Int)
              , "command"     .= ("initialize" :: String)
              , "type"        .= ("response" :: String)
              ]
            shouldReceive h
              [ "type"     .= ("event" :: String)
              , "event"    .= ("initialized" :: String)
              ]

      it "Should receive configuration done and stop event" $ do
          withNewClient $ \h -> do
            send h
              [ "command" .= ("configurationDone" :: String)
              , "seq"     .= (100 :: Int)
              , "type"    .= ("request" :: String)
              ]
            shouldReceive h
              [ "seq"         .= (101 :: Int)
              , "request_seq" .= (100 :: Int)
              , "command"     .= ("configurationDone" :: String)
              , "type"        .= ("response" :: String)
              ]
            shouldReceive h
              [ "type"     .= ("event" :: String)
              , "event"    .= ("stopped" :: String)
              ]

      it "Should handle a malformed request before initialization" $ do
        withNewClient $ \h -> do
          hPutStrLn h "invalid"
          hPutStrLn h ""
          hFlush h
        withNewClient sendInitialize

      it "Should destroy the debug session when the client disconnects" $ do
        let expectedSessionId = "200"
        withNewClient $ \h -> do
          sendInitialize h
          sendConfigurationDone h 200
        waitForSessionStop stoppedSessions expectedSessionId

      it "Should destroy the debug session after a malformed request" $ do
        let expectedSessionId = "201"
        withNewClient $ \h -> do
          sendInitialize h
          sendConfigurationDone h 201
          hPutStrLn h "Content-Length: 1"
          hPutStrLn h ""
          hPutStr h "{"
          hFlush h
        waitForSessionStop stoppedSessions expectedSessionId

      it "Should not destroy another connection's session after an explicit disconnect" $ do
        let sharedSessionId = "203"
        outcome <- newEmptyMVar
        withNewClient $ \first -> do
          sendInitialize first
          sendConfigurationDone first 203
          sendDisconnect first 300
          destroyedByDisconnect <- awaitSessionStop stoppedSessions sharedSessionId 2_000_000
          withNewClient $ \second -> do
            sendInitialize second
            sendConfigurationDone second 203
            hClose first
            destroyedByStaleCleanup <- awaitSessionStop stoppedSessions sharedSessionId 200_000
            putMVar outcome (destroyedByDisconnect, destroyedByStaleCleanup)
        (destroyedByDisconnect, destroyedByStaleCleanup) <- takeMVar outcome
        destroyedByDisconnect `shouldBe` True
        destroyedByStaleCleanup `shouldBe` False
        waitForSessionStop stoppedSessions sharedSessionId

-- | Sends an initialize request and checks the response and initialized event
sendInitialize :: Handle -> IO ()
sendInitialize h = do
  send h
    [ "command" .= ("initialize" :: String)
    , "seq"     .= (1 :: Int)
    , "type"    .= ("request" :: String)
    ]
  shouldReceive h
    [ "seq"         .= (2 :: Int)
    , "request_seq" .= (1 :: Int)
    , "command"     .= ("initialize" :: String)
    , "type"        .= ("response" :: String)
    ]
  shouldReceive h
    [ "type"  .= ("event" :: String)
    , "event" .= ("initialized" :: String)
    ]

sendConfigurationDone :: Handle -> Int -> IO ()
sendConfigurationDone h requestSeq = do
  send h
    [ "command" .= ("configurationDone" :: String)
    , "seq"     .= requestSeq
    , "type"    .= ("request" :: String)
    ]
  shouldReceive h
    [ "seq"         .= (requestSeq + 1)
    , "request_seq" .= requestSeq
    , "command"     .= ("configurationDone" :: String)
    , "type"        .= ("response" :: String)
    ]
  shouldReceive h
    [ "type"  .= ("event" :: String)
    , "event" .= ("stopped" :: String)
    ]

sendDisconnect :: Handle -> Int -> IO ()
sendDisconnect h requestSeq = do
  send h
    [ "command" .= ("disconnect" :: String)
    , "seq"     .= requestSeq
    , "type"    .= ("request" :: String)
    ]
  shouldReceive h
    [ "seq"         .= (requestSeq + 1)
    , "request_seq" .= requestSeq
    , "command"     .= ("disconnect" :: String)
    , "type"        .= ("response" :: String)
    , "success"     .= True
    ]

-- | Waits up to the given number of microseconds for a session to stop.
-- Does not assert, so it is safe inside 'withNewClient', which retries on failure.
awaitSessionStop :: TChan SessionId -> SessionId -> Int -> IO Bool
awaitSessionStop stoppedSessions expectedSessionId micros =
  maybe False (const True) <$> timeout micros waitForStop
  where
    waitForStop = do
      stoppedSession <- atomically $ readTChan stoppedSessions
      unless (stoppedSession == expectedSessionId) waitForStop

waitForSessionStop :: TChan SessionId -> SessionId -> IO ()
waitForSessionStop stoppedSessions expectedSessionId =
  awaitSessionStop stoppedSessions expectedSessionId 2_000_000 `shouldReturn` True

-- | Mock server communication, used in test runner
--
mockServerTalk
  :: TChan SessionId
  -> Command
  -> Adaptor () Request ()
mockServerTalk _ CommandInitialize = do
  sendInitializeResponse
  sendInitializedEvent
mockServerTalk stoppedSessions CommandConfigurationDone = do
  registeredSessionId <- T.pack . show <$> getRequestSeqNum
  registerNewDebugSession registeredSessionId ()
    [ \_ -> bracket_ (pure ())
        (atomically $ writeTChan stoppedSessions registeredSessionId)
        (forever $ threadDelay 10_000_000)
    ]
  sendConfigurationDoneResponse
  sendStoppedEvent defaultStoppedEvent
mockServerTalk _ CommandDisconnect = do
  destroyDebugSession
  sendDisconnectResponse
mockServerTalk _ _ = pure ()

-- | Sample port shared amongst client and server
--
testPort :: Int
testPort = 8001

-- | Sample host shared amongst client and server
--
testHost :: String
testHost = "localhost"

-- | Runs server in a thread, 'withAsync' ensures cleanup.
--
withServer :: TChan SessionId -> IO () -> IO ()
withServer stoppedSessions test = withAsync server (const test)
  where
    server = runDAPServer config (mockServerTalk stoppedSessions)
    sc = defaultCapabilities
      { supportsConfigurationDoneRequest      = True
      , supportsHitConditionalBreakpoints     = True
      , supportsModulesRequest                = True
      , additionalModuleColumns               = [ defaultColumnDescriptor
                                                  { columnDescriptorAttributeName = "Extra"
                                                  , columnDescriptorLabel = "Label"
                                                  }
                                                ]
      , supportsValueFormattingOptions        = True
      , supportTerminateDebuggee              = True
      , supportsLoadedSourcesRequest          = True
      }
    config = ServerConfig
      { host = testHost
      , port = testPort
      , serverCapabilities = sc
      , debugLogging = False
      }

-- | Spawns a new mock client that connects to the mock server.
--
withNewClient :: (Handle -> IO ()) -> IO ()
withNewClient continue = flip catch exceptionHandler $
  connect testHost (show testPort) $ \(socket, _) -> do
    h <- socketToHandle socket ReadWriteMode
    hSetNewlineMode h NewlineMode { inputNL = CRLF, outputNL = CRLF }
    continue h `finally` hClose h
      where
        exceptionHandler :: SomeException -> IO ()
        exceptionHandler _ = do
          threadDelay 100
          putStrLn "Retrying connection..."
          withNewClient continue

-- | Helper to send JSON payloads to the server
--
send :: Handle -> [Pair] -> IO ()
send h message = do
  BL8.hPutStr h $ cs (encodeBaseProtocolMessage (object message))
  hFlush h

-- | Helper to receive JSON payloads to the client
-- checks if 'Handle' returns a subset expected payload
--
shouldReceive
  :: Handle
  -- ^ Handle to receive bytes from
  -> [Pair]
  -- ^ Subset of JSON values that should be present in the payload
  -> IO ()
shouldReceive h expected = do
  case object expected of
    Object ex ->
      readPayload h >>= \case
        Left e -> fail e
        Right actual
          | toHashMapText ex `H.isSubmapOf` toHashMapText actual -> pure ()
          | otherwise -> encodePretty actual `shouldBe` encodePretty ex
    _ -> fail "Invalid JSON"
