{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE LambdaCase #-}
module Backend
  ( backend
  , run
  ) where

import           Common.Route
import           Control.Concurrent (ThreadId, forkIO, killThread, myThreadId, threadDelay, throwTo)
import           Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar, withMVar)
import           Control.Exception (SomeException, displayException, mask_, throwIO)
import           Control.Lens
import           Control.Monad (forever, when)
import           Control.Monad.Catch (catch, finally, onException)
import           Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import           Data.Foldable (for_, traverse_)
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Network.WebSockets as WS
import           Network.WebSockets.Snap (runWebSocketsSnap)
import           Obelisk.Backend
import           Obelisk.Route
import           System.Exit (ExitCode (ExitSuccess))
import           System.FilePath ((</>))
import           System.IO (hPutStrLn, stderr)
import           System.Posix.Signals (Handler (CatchOnce), installHandler, sigINT, sigTERM)

import qualified Frontend
import           Paths (dataDir)
import           Storage (Store (..), StorageError (..))
import qualified Storage

newtype ClientId =
  ClientId Int
  deriving stock (Show, Eq, Ord)
  deriving newtype Enum

type BoardName = T.Text

data ServerState =
  ServerState
    { _ssClients         :: M.Map ClientId WS.Connection
    , _ssClientIdSeq     :: ClientId
    , _ssFrontendState   :: Frontend.Model
    , _ssPendingSave     :: Bool
    , _ssInactivityTimer :: Maybe ThreadId
    }

makeLenses ''ServerState

-- | Serve the app. This is the entry point of the backend executable, so it
-- is what @ob-run@ relinks and restarts on each change.
run :: IO ()
run = runBackendWith config backend Frontend.frontend
  where
    config = BackendConfig
      { _backendConfig_runSnap = runSnapWithCommandLineArgs
      , _backendConfig_staticAssets = StaticAssets
          { _staticAssets_processed = dataDir </> "static.assets"
          , _staticAssets_unprocessed = dataDir </> "static"
          }
      , _backendConfig_frontendGhcjsAssets = StaticAssets
          { _staticAssets_processed = dataDir </> "frontend.jsexe.assets"
          , _staticAssets_unprocessed = dataDir </> "frontend.jsexe"
          }
      , _backendConfig_ghcjsWidgets = defaultGhcjsWidgets
      }

backend :: Backend BackendRoute FrontendRoute
backend = Backend
  { _backend_run = \serve -> do

      store <- Storage.storeFromEnv
      logMsg $ "Saving boards to " <> T.unpack (storeDescription store)

      -- an MVar containing a map of state MVars for each board instance
      boardsMVar <- newMVar M.empty :: IO (MVar (M.Map T.Text (MVar ServerState)))

      -- Only one save pass at a time: the timer's and the shutdown's.
      saveLock <- newMVar ()
      let saveAll = withMVar saveLock $ \() ->
            saveBoards store =<< readMVar boardsMVar

      -- Save boards that changed every 60 secs
      _ <- forkIO . forever $ do
        threadDelay 60000000
        saveAll

      -- On SIGTERM (a pod being stopped) or SIGINT, save every changed board
      -- before exiting. Kubernetes allows 30 seconds by default.
      mainThread <- myThreadId
      for_ [sigTERM, sigINT] $ \sig ->
        installHandler sig (CatchOnce $ do
          logMsg "Shutting down: saving boards"
          saveAll
          throwTo mainThread ExitSuccess) Nothing

      serve $ \case
        BackendRouteMissing :/ _ -> pure ()
        BackendRouteWebSocket :/ boardName -> do
          stateMVar <- liftIO . modifyMVar boardsMVar $ \boardMap ->
            case M.lookup boardName boardMap of
              Nothing -> do
                -- if the board isn't loaded, load it or start a new one
                loaded <- loadBoard store boardName
                s <- newMVar ServerState
                       { _ssClients         = M.empty
                       , _ssClientIdSeq     = ClientId 0
                       , _ssFrontendState   = loaded
                       , _ssPendingSave     = False
                       , _ssInactivityTimer = Nothing
                       }

                pure (M.insert boardName s boardMap, s)

              Just s -> pure (boardMap, s)

          runWebSocketsSnap $ websocketsServer stateMVar
  , _backend_routeEncoder = fullRouteEncoder
  }

websocketsServer :: MVar ServerState -> WS.ServerApp
websocketsServer serverState pending = do
  (clientId, conn) <- addClient serverState pending

  let disconnect = modifyMVar_ serverState
                               (pure . (ssClients . at clientId .~ Nothing))

  _ <- flip finally disconnect
     . WS.withPingThread conn 30 (pure ())
     . forever
     $ talkToClient serverState clientId conn

  pure ()

addClient :: MVar ServerState -> WS.PendingConnection -> IO (ClientId, WS.Connection)
addClient serverState pending = do
  modifyMVar serverState $ \s -> do
    conn <- WS.acceptRequest pending

    WS.sendTextData conn . Aeson.encode
                         . Frontend.mkReplaceEvent
                         $ _ssFrontendState s

    let clientId = _ssClientIdSeq s

    pure ( s & ssClientIdSeq %~ succ
             & ssClients . at clientId ?~ conn
         , (clientId, conn)
         )

talkToClient :: MVar ServerState -> ClientId -> WS.Connection -> IO ()
talkToClient serverState clientId conn = do
  -- forward received messages to the other clients
  msg <- WS.receiveData conn

  -- apply the event to the server's frontend model
  case Aeson.decodeStrict msg of
    Just ev -> modifyMVar_ serverState $ \s -> do
      let (newFrontend, newState) =
            s & ssPendingSave .~ True
              & ssFrontendState <%~ Frontend.applyEvent ev

      -- send full sync to client on key events
      when (Frontend.isKeyEvent ev) $
         WS.sendTextData
           conn
           (Aeson.encode $ Frontend.mkReplaceEvent newFrontend)

      newState' <-
        if Frontend.isActivityEvent ev
         then setInactivityTimer newState serverState
         else pure newState

      -- send message to other clients
      broadcast newState' (Just clientId) msg

      pure newState'

    Nothing -> pure ()

-- Send a message to all clients, excluding the sender if applicable
broadcast :: ServerState -> Maybe ClientId -> BS.ByteString -> IO ()
broadcast serverState mbSenderId msg =
  let clients = maybe id M.delete mbSenderId $ _ssClients serverState
   in traverse_ (`WS.sendTextData` msg) clients

-- | Save every board that changed since its last save. The upload happens
-- outside the board's lock, so clients are not held up by storage; a board
-- whose save fails stays marked as changed and is retried on the next pass.
saveBoards :: Store -> M.Map BoardName (MVar ServerState) -> IO ()
saveBoards store boardMap =
  ifor_ boardMap $ \boardName stateMVar -> do
    pending <- modifyMVar stateMVar $ \s ->
      pure ( s & ssPendingSave .~ False
           , if _ssPendingSave s then Just (_ssFrontendState s) else Nothing )
    for_ pending $ \model ->
      storeSave store boardName (Aeson.encode model)
        `catch` \(e :: SomeException) -> do
          logMsg $ "Failed to save board " <> T.unpack boardName <> ": " <> displayException e
          modifyMVar_ stateMVar (pure . (ssPendingSave .~ True))

-- | Load a saved board, or a new one if none is saved. Throws if the saved
-- board can't be read, rather than starting an empty board that would be
-- saved over it.
loadBoard :: Store -> BoardName -> IO Frontend.Model
loadBoard store boardName = do
  saved <- storeLoad store boardName
    `onException` logMsg ("Failed to load board " <> T.unpack boardName)
  case Aeson.eitherDecode <$> saved of
    Nothing -> pure Frontend.initModel
    Just (Right model) -> pure model
    Just (Left err) -> do
      let msg = "Could not decode saved board " <> T.unpack boardName <> ": " <> err
      logMsg msg
      throwIO (StorageError msg)

logMsg :: String -> IO ()
logMsg = hPutStrLn stderr

-- Spawn a thread that will send the inactivity event to all of a board's clients
-- after a timer expires. First kills the current inactivity timer if there is
-- one.
setInactivityTimer :: ServerState -> MVar ServerState -> IO ServerState
setInactivityTimer currentState stateMVar = do
  traverse_ killThread $ _ssInactivityTimer currentState
  tid <- forkIO $ do
    threadDelay 4000000 -- wait before becoming inactive

    let inactivityEv = Frontend.mkInactivityEvent

    mask_ . modifyMVar_ stateMVar $ \s -> do
      broadcast s Nothing . BSL.toStrict
        $ Aeson.encode inactivityEv
      pure $ s & ssFrontendState %~ Frontend.applyEvent inactivityEv
               & ssInactivityTimer .~ Nothing

  pure $ currentState & ssInactivityTimer ?~ tid

