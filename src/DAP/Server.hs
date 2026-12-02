-----------------------------------------------------------------------------
-- |
-- Module      :  DAP.Server
-- Copyright   :  (C) 2023 David M. Johnson
-- License     :  BSD3-style (see the file LICENSE)
-- Stability   :  experimental
-- Portability :  non-portable
----------------------------------------------------------------------------
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ScopedTypeVariables        #-}
{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE RecordWildCards            #-}
{-# LANGUAGE DeriveAnyClass             #-}
{-# LANGUAGE NamedFieldPuns             #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE LambdaCase                 #-}
{-# LANGUAGE ViewPatterns               #-}
----------------------------------------------------------------------------
module DAP.Server
  ( runDAPServer
  , runDAPServerWithLogger
  , runDAPServerWithSocket
  , withDAPServerSocket
  , readPayload
  , TerminateServer(..)
  ) where
----------------------------------------------------------------------------
import           Control.Monad              ( when, forever )
import           Control.Concurrent         ( ThreadId, myThreadId, throwTo )
import           Control.Concurrent.MVar    ( newMVar )
import           Control.Concurrent.STM     ( newTVarIO )
import           Control.Exception          ( Exception
                                            , SomeAsyncException(..)
                                            , SomeException
                                            , IOException
                                            , catch
                                            , fromException
                                            , toException
                                            , throwIO )
import           Control.Monad              ( void )
import           Data.Aeson                 ( decodeStrict, eitherDecode, Value, FromJSON, Result (..), fromJSON )
import           Data.Aeson.Encode.Pretty   ( encodePretty )
import           Data.ByteString            ( ByteString )
import           Data.Char                  ( isDigit )
import           Data.IORef                 ( newIORef )
import           Network.Simple.TCP         ( acceptFork, listen, HostPreference(Host) )
import           Network.Socket             ( socketToHandle, socketPort, withSocketsDo, SockAddr, Socket )
import           System.IO                  ( hClose, hSetNewlineMode, Handle, Newline(CRLF)
                                            , NewlineMode(NewlineMode, outputNL, inputNL)
                                            , IOMode(ReadWriteMode) )
import           System.IO.Error            ( isEOFError )
import           System.Exit                ( exitWith, ExitCode(ExitSuccess) )
import           Text.Read                  ( readMaybe )
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.ByteString.Char8      as BS
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Control.Monad.Reader
----------------------------------------------------------------------------
import           DAP.Types
import           DAP.Internal
import           DAP.Utils
import           DAP.Adaptor
import           DAP.Log
----------------------------------------------------------------------------

stdoutLogger :: IO (LogAction IO T.Text)
stdoutLogger = do
  handleLock               <- newMVar ()
  return $ LogAction $ \msg -> do
    withLock handleLock $ do
      T.putStrLn msg

-- | An exception to throw if you want to stop the server execution from a
-- client. This is useful if you launch a new server per debugging session and
-- want to terminate it at the end.
data TerminateServer = TerminateServer
  deriving (Show, Exception)

-- | Simpler version of 'runDAPServerWithLogger'.
--
-- If you don't need a custom logger or to observe reverse request responses.
runDAPServer :: ServerConfig -> (Command -> Adaptor app Request ()) -> IO ()
runDAPServer config communicate = do
  l <- stdoutLogger
  runDAPServerWithLogger (cmap renderDAPLog l) config communicate (const (pure ()))

runDAPServerWithLogger
  :: LogAction IO DAPLog
  -> ServerConfig
  -- ^ Top-level Server configuration, global across all debug sessions
  -> (Command -> Adaptor app Request ())
  -- ^ A function to facilitate communication between DAP clients, debug adaptors and debuggers
  -> (ReverseRequestResponse -> Adaptor app () ())
  -- ^ A function to receive reverse-request-responses from DAP clients
  -> IO ()
runDAPServerWithLogger rawLogAction serverConfig communicate ackResp =
  withDAPServerSocket serverConfig $ \listenSocket ->
    runDAPServerWithSocket rawLogAction serverConfig listenSocket communicate ackResp

-- | Binds a socket to the 'host' and 'port' of the 'ServerConfig', listens on
-- it, and runs the action with it. The socket is closed when the action ends.
-- 'runDAPServerWithLogger' binds its socket with this function.
--
-- With port 0 the OS chooses a free port. Read it with
-- 'Network.Socket.socketPort', then pass the socket to
-- 'runDAPServerWithSocket'.
withDAPServerSocket :: ServerConfig -> (Socket -> IO a) -> IO a
withDAPServerSocket ServerConfig {..} k = withSocketsDo $
  listen (Host host) (show port) (k . fst)

-- | Like 'runDAPServerWithLogger', but serves clients on a socket that the
-- caller has already bound and set to listen, for example with
-- 'withDAPServerSocket'. The 'host' and 'port' fields of the 'ServerConfig'
-- are not used.
--
-- Use this to bind port 0 and read the port that the OS chose (for example
-- with 'Network.Socket.socketPort') before any client connects. If a program
-- picks a free port and then passes it to the server, another socket can take
-- the port before the server binds it.
--
-- The caller owns the socket and must close it.
runDAPServerWithSocket
  :: LogAction IO DAPLog
  -> ServerConfig
  -- ^ Top-level Server configuration, global across all debug sessions
  -> Socket
  -- ^ A bound socket that listens for connections
  -> (Command -> Adaptor app Request ())
  -- ^ A function to facilitate communication between DAP clients, debug adaptors and debuggers
  -> (ReverseRequestResponse -> Adaptor app () ())
  -- ^ A function to receive reverse-request-responses from DAP clients
  -> IO ()
runDAPServerWithSocket rawLogAction serverConfig@ServerConfig {..} listenSocket communicate ackResp = do
  let logAction = cfilter (\msg -> if debugLogging then True else severity msg /= DEBUG) rawLogAction
  boundPort <- socketPort listenSocket
  logAction <& (mkDebugMessage $ (T.pack ("Running DAP server on " <> show boundPort <> "...")))
  appStore <- newTVarIO mempty
  mainThread <- myThreadId
  let
    handleClient (socket, address) = do
      logAction <& mkDebugMessage (T.pack ("TCP connection established from " ++ show address))
      handle <- socketToHandle socket ReadWriteMode
      hSetNewlineMode handle NewlineMode { inputNL = CRLF, outputNL = CRLF }
      adaptorStateMVar <- initAdaptorState logAction handle address appStore serverConfig
      serviceClient communicate ackResp adaptorStateMVar
        `catch` exceptionHandler logAction handle address debugLogging mainThread
    -- The same loop as in 'Network.Simple.TCP.serve': if one connection
    -- fails before we accept it, keep serving the next ones.
    server = forever $
      void (acceptFork listenSocket handleClient) `catch` \(e :: SomeException) ->
        case fromException e of
          Just (SomeAsyncException _) -> throwIO e
          Nothing -> logAction <& GenericMessage ERROR
            (T.pack ("Exception when accepting a connection: " <> show e))
  server `catch` \(SomeAsyncException e) ->
    case fromException $ toException e of
      Just TerminateServer -> exitWith ExitSuccess
      _                    -> throwIO e

-- | Initializes the Adaptor
--
initAdaptorState
  :: LogAction IO DAPLog
  -> Handle
  -> SockAddr
  -> AppStore app
  -> ServerConfig
  -> IO (AdaptorLocal app ())
initAdaptorState logAction handle address appStore serverConfig = do
  handleLock               <- newMVar ()
  sessionId                <- newIORef Nothing
  let request = ()
  let clientCapabilities = Nothing
  pure AdaptorLocal
    { ..
    }
----------------------------------------------------------------------------
-- | Communication loop between editor and adaptor
-- Evaluates the current 'Request' located in the 'AdaptorState'
-- Fetches, updates and recurses on the next 'Request'
--
-- Similarly, if the client responded to a reverse request then we execute the
-- acknowledge action (which, notably, is not an @'Adaptor' _ 'Request'@
-- because there's no 'Request' to reply to)
serviceClient
  :: (Command -> Adaptor app Request ())
  -> (ReverseRequestResponse -> Adaptor app () ())
  -> AdaptorLocal app ()
  -> IO ()
serviceClient communicate ackResp lcl = do
  rrr_or_nextRequest <- runAdaptorPoly lcl st getRequest
  lcl' <- case rrr_or_nextRequest of
    Right nextRequest -> do
      let lcl' = lcl{ request = nextRequest, clientCapabilities = clientCaps nextRequest }
      runAdaptorRequest lcl' st $
        communicate (command nextRequest)
      pure (void lcl')
    Left rrr -> do
      runAdaptorPoly lcl st $ ackResp rrr
      pure lcl
  serviceClient communicate ackResp lcl'
  where
    st = AdaptorState MessageTypeResponse []
    clientCaps Request{command = CommandInitialize, args = Just (fromJSON -> Success v) }
      = Just v
    clientCaps _ = clientCapabilities lcl
----------------------------------------------------------------------------
-- | Handle exceptions from client threads, parse and log accordingly.
-- Detects if client failed with `TerminateServer` and kills the server accordingly by sending an exception to the main thread.
exceptionHandler :: LogAction IO DAPLog -> Handle -> SockAddr -> Bool -> ThreadId -> SomeException -> IO ()
exceptionHandler logAction handle address shouldLog serverThread (e :: SomeException) = do
  let
    dumpError
      | Just TerminateServer      <- fromException e
          = do
            logger logAction ERROR address Nothing
              $ withBraces
              $ T.pack ("Server terminated!")
            throwTo serverThread (SomeAsyncException TerminateServer)
      | Just (ParseException msg) <- fromException e
          = logger logAction ERROR address Nothing
            $ withBraces
            $ T.pack ("Parse Exception encountered: " <> msg)
      | Just (err :: IOException) <- fromException e, isEOFError err
          = logger logAction INFO address (Just SENT)
            $ withBraces "Client has ended its connection"
      | otherwise
          = logger logAction ERROR address Nothing
            $ withBraces
            $ T.pack ("Unknown Exception: " <> show e)
  when shouldLog $ do
    dumpError
    logger logAction INFO address (Just SENT) (withBraces "Closing Connection")
  hClose handle
----------------------------------------------------------------------------
-- | Internal function for parsing a 'ProtocolMessage' header
-- This function also dispatches on 'talk'
--
-- 'parseHeader' Attempts to parse 'Content-Length: <byte-count>'
-- Helper function for parsing message headers
-- e.g. ("Content-Length: 11\r\n")
getRequest :: Adaptor app r (Either ReverseRequestResponse Request)
getRequest = do
  handle <- getHandle
  header <- liftIO $ getHeaderHandle handle
  case header of
    Left errorMessage -> do
      logError (T.pack errorMessage)
      liftIO $ throwIO (ParseException errorMessage)
    Right count -> do
      body <- liftIO $ BS.hGet handle count
      debugMessage RECEIVED
          ("\n" <> encodePretty (decodeStrict body :: Maybe Value))
      case eitherDecode (BL8.fromStrict body) of
        Left couldn'tDecodeBody -> do
          -- As a fallback, try to parse a reverse request response
          case eitherDecode (BL8.fromStrict body) of
            Right rrr -> pure (Left rrr)
            Left _ -> do
              -- No luck, report fail to parse command:
              logError (T.pack couldn'tDecodeBody)
              liftIO $ throwIO (ParseException couldn'tDecodeBody)
        Right request ->
          pure (Right request)

getHeaderHandle :: Handle -> IO (Either String PayloadSize)
getHeaderHandle handle = do
  headerBytes <- BS.hGetLine handle
  void (BS.hGetLine handle)
  pure $ parseHeader headerBytes


----------------------------------------------------------------------------
-- | Parses the HeaderPart of all ProtocolMessages
parseHeader :: ByteString -> Either String PayloadSize
parseHeader bytes =
  let byteSize = BS.takeWhile isDigit (BS.drop (BS.length "Content-Length: ") bytes)
  in case readMaybe (BS.unpack byteSize) of
        Just contentLength ->
          Right contentLength
        Nothing ->
          Left ("Invalid payload: " <> BS.unpack bytes)
----------------------------------------------------------------------------
-- | Helper function to parse a 'ProtocolMessage', extracting it's body.
-- used for testing.
--
readPayload :: FromJSON json => Handle -> IO (Either String json)
readPayload handle = do
  headerBytes <- BS.hGetLine handle
  void (BS.hGetLine handle)
  case parseHeader headerBytes of
    Left e -> pure (Left e)
    Right count -> do
      body <- BS.hGet handle count
      pure $ eitherDecode (BL8.fromStrict body)
----------------------------------------------------------------------------
