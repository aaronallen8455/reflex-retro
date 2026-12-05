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
import           Control.Monad (forever, void, when)
import           Control.Monad.Catch (catch, finally, onException)
import           Control.Monad.IO.Class (liftIO)
import           Data.Aeson ((.:))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.CaseInsensitive as CI
import           Data.Foldable (for_, traverse_)
import qualified Data.Map as M
import           Data.Maybe (mapMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Network.WebSockets as WS
import           Network.WebSockets.Snap (runWebSocketsSnap)
import           Obelisk.Backend
import           Obelisk.Route
import qualified Snap.Core as Snap
import           System.Exit (ExitCode (ExitSuccess))
import           System.FilePath ((</>))
import           System.IO (hPutStrLn, stderr)
import           System.Posix.Signals (Handler (CatchOnce), installHandler, sigINT, sigTERM)
import           System.Timeout (timeout)

import           Auth (Auth (..))
import qualified Auth
import qualified Frontend
import           Paths (dataDir)
import           Protocol
import           Storage (Store (..), StorageError (..))
import qualified Storage

newtype ClientId =
  ClientId Int
  deriving stock (Show, Eq, Ord)
  deriving newtype Enum

type BoardName = T.Text

data Client = Client
  { clientUser :: T.Text
  , clientConn :: WS.Connection
  }

data ServerState =
  ServerState
    { _ssClients         :: M.Map ClientId Client
    , _ssClientIdSeq     :: ClientId
    , _ssFrontendState   :: Frontend.Model
    , _ssAccess          :: Access
    , _ssPendingSave     :: Bool
    , _ssInactivityTimer :: Maybe ThreadId
    }

makeLenses ''ServerState

-- | A board as saved: its access with it, so that both are written, and
-- expire, together.
data SavedBoard = SavedBoard Access Frontend.Model

instance Aeson.ToJSON SavedBoard where
  toJSON (SavedBoard access model) = Aeson.object ["access" Aeson..= access, "board" Aeson..= model]

instance Aeson.FromJSON SavedBoard where
  parseJSON = Aeson.withObject "board" $ \o -> SavedBoard <$> o .: "access" <*> o .: "board"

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
      auth <- Auth.authFromEnv
      logMsg $ "Sign-in: " <> T.unpack (authDescription auth)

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
          request <- Snap.getRequest
          let header name = Snap.getHeader (CI.mk name) request
          -- A browser sends its cookies, IAP's included, with a websocket
          -- request from any site; only accept the app's own pages.
          if not (sameOrigin (header "Origin") (header "Host"))
            then do
              Snap.modifyResponse (Snap.setResponseStatus 403 "Forbidden")
              Snap.writeBS "Cross-origin websocket refused"
            else do
              user <- liftIO (authenticate auth header)
              runWebSocketsSnap $ \pending -> do
                conn <- WS.acceptRequest pending
                case user of
                  Left reason -> do
                    logMsg $ "Refused board " <> T.unpack boardName <> ": " <> reason
                    deny conn NotSignedIn
                  Right email ->
                    openBoard store auth boardsMVar boardName email conn
  , _backend_routeEncoder = fullRouteEncoder
  }

-- | Whether a request's Origin header, if any, names the host it was sent to.
sameOrigin :: Maybe BS.ByteString -> Maybe BS.ByteString -> Bool
sameOrigin Nothing _ = True -- not from a browser
sameOrigin (Just origin) host =
  Just (CI.mk (dropScheme origin)) == fmap CI.mk host
  where
    dropScheme o = maybe o (BS.drop 3 . snd) $
      let (scheme, rest) = BS.breakSubstring "://" o
       in if BS.null rest then Nothing else Just (scheme, rest)

-- | Connect a signed-in user to a board: load it, or create it if they may,
-- then check that they can open it.
openBoard :: Store -> Auth -> MVar (M.Map BoardName (MVar ServerState)) -> BoardName -> T.Text -> WS.Connection -> IO ()
openBoard store auth boardsMVar boardName email conn = do
  found <- modifyMVar boardsMVar $ \boardMap ->
    case M.lookup boardName boardMap of
      Just s -> pure (boardMap, Just s)
      Nothing -> do
        loaded <- loadBoard store boardName
        let newState access model pending = newMVar ServerState
              { _ssClients         = M.empty
              , _ssClientIdSeq     = ClientId 0
              , _ssFrontendState   = model
              , _ssAccess          = access
              , _ssPendingSave     = pending
              , _ssInactivityTimer = Nothing
              }
        case loaded of
          Just (SavedBoard access model) -> do
            s <- newState access model False
            pure (M.insert boardName s boardMap, Just s)
          Nothing
            | authCanCreate auth email -> do
                logMsg $ "Board " <> T.unpack boardName <> " created by " <> T.unpack email
                -- Saved on the next pass, so its owner is recorded even if
                -- nothing on it changes.
                s <- newState (Access (S.singleton email) S.empty False) Frontend.initModel True
                pure (M.insert boardName s boardMap, Just s)
            | otherwise -> pure (boardMap, Nothing)

  case found of
    Nothing -> deny conn NoSuchBoard
    Just stateMVar -> do
      joined <- modifyMVar stateMVar $ \s ->
        if canOpen email (_ssAccess s)
          then do
            send conn (AccessInfo email (_ssAccess s))
            send conn (BoardEvent (Frontend.mkReplaceEvent (_ssFrontendState s)))
            let clientId = _ssClientIdSeq s
            pure ( s & ssClientIdSeq %~ succ
                     & ssClients . at clientId ?~ Client email conn
                 , Right clientId )
          else pure (s, Left (accessOwners (_ssAccess s)))
      case joined of
        Left owners -> deny conn (NoAccess owners)
        Right clientId -> do
          let disconnect = modifyMVar_ stateMVar
                                       (pure . (ssClients . at clientId .~ Nothing))
          flip finally disconnect
            . WS.withPingThread conn 30 (pure ())
            . forever
            $ talkToClient stateMVar clientId email conn

send :: WS.Connection -> ServerMsg -> IO ()
send conn = WS.sendTextData conn . Aeson.encode

-- | Tell the client why, and close the connection.
deny :: WS.Connection -> Denied -> IO ()
deny conn denied = do
  send conn (AccessDenied denied)
  WS.sendClose conn ("access denied" :: T.Text)
  -- Wait for the client to acknowledge the close.
  void . timeout 5000000 $
    forever (WS.receiveDataMessage conn)
      `catch` \(_ :: WS.ConnectionException) -> pure ()

talkToClient :: MVar ServerState -> ClientId -> T.Text -> WS.Connection -> IO ()
talkToClient serverState clientId email conn = do
  msg <- WS.receiveData conn

  case Aeson.decodeStrict msg of
    Just (ClientBoardEvent ev) -> modifyMVar_ serverState $ \s -> do
      -- apply the event to the server's frontend model
      let (newFrontend, newState) =
            s & ssPendingSave .~ True
              & ssFrontendState <%~ Frontend.applyEvent ev

      -- send full sync to client on key events
      when (Frontend.isKeyEvent ev) $
        send conn (BoardEvent (Frontend.mkReplaceEvent newFrontend))

      newState' <-
        if Frontend.isActivityEvent ev
         then setInactivityTimer newState serverState
         else pure newState

      -- forward the event to the other clients
      broadcast newState' (Just clientId) (BoardEvent ev)

      pure newState'

    Just (SetAccess requested) -> modifyMVar_ serverState $ \s -> do
      let clean = S.fromList . mapMaybe normalizeEmail . S.toList
          owners = clean (accessOwners requested)
          access = Access
            { accessOwners = owners
            , accessMembers = clean (accessMembers requested) `S.difference` owners
            , accessOrgWide = accessOrgWide requested
            }
      if not (isOwner email (_ssAccess s))
        then do
          logMsg $ "Ignored an access change from " <> T.unpack email <> ", who isn't an owner"
          pure s
        else if S.null owners
        then do
          logMsg $ "Ignored an access change from " <> T.unpack email <> " that left no owners"
          -- Resend the unchanged access, so the client's view stays right.
          send conn (AccessInfo email (_ssAccess s))
          pure s
        else do
          when (owners /= accessOwners (_ssAccess s)) $
            logMsg $ "Owners of a board set by " <> T.unpack email <> ": "
              <> T.unpack (T.intercalate ", " (S.toList owners))
          -- Update everyone still allowed in; close the others' connections.
          let (staying, leaving) = M.partition ((`canOpen` access) . clientUser) (_ssClients s)
          for_ staying $ \c -> send (clientConn c) (AccessInfo (clientUser c) access)
          for_ leaving $ \c -> do
            send (clientConn c) (AccessDenied (NoAccess owners))
            WS.sendClose (clientConn c) ("access removed" :: T.Text)
          pure $ s & ssAccess .~ access
                   & ssClients .~ staying
                   & ssPendingSave .~ True

    Nothing -> pure ()

-- Send a message to all clients, excluding the sender if applicable
broadcast :: ServerState -> Maybe ClientId -> ServerMsg -> IO ()
broadcast serverState mbSenderId msg =
  let clients = maybe id M.delete mbSenderId $ _ssClients serverState
      bytes = Aeson.encode msg
   in traverse_ ((`WS.sendTextData` bytes) . clientConn) clients

-- | Save every board that changed since its last save. The upload happens
-- outside the board's lock, so clients are not held up by storage; a board
-- whose save fails stays marked as changed and is retried on the next pass.
saveBoards :: Store -> M.Map BoardName (MVar ServerState) -> IO ()
saveBoards store boardMap =
  ifor_ boardMap $ \boardName stateMVar -> do
    pending <- modifyMVar stateMVar $ \s ->
      pure ( s & ssPendingSave .~ False
           , if _ssPendingSave s
               then Just (SavedBoard (_ssAccess s) (_ssFrontendState s))
               else Nothing )
    for_ pending $ \saved ->
      storeSave store boardName (Aeson.encode saved)
        `catch` \(e :: SomeException) -> do
          logMsg $ "Failed to save board " <> T.unpack boardName <> ": " <> displayException e
          modifyMVar_ stateMVar (pure . (ssPendingSave .~ True))

-- | Load a saved board, or 'Nothing' if none is saved. Throws if the saved
-- board can't be read, rather than treating it as missing, which would let
-- it be created again and saved over.
loadBoard :: Store -> BoardName -> IO (Maybe SavedBoard)
loadBoard store boardName = do
  saved <- storeLoad store boardName
    `onException` logMsg ("Failed to load board " <> T.unpack boardName)
  case Aeson.eitherDecode <$> saved of
    Nothing -> pure Nothing
    Just (Right board) -> pure (Just board)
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
      broadcast s Nothing (BoardEvent inactivityEv)
      pure $ s & ssFrontendState %~ Frontend.applyEvent inactivityEv
               & ssInactivityTimer .~ Nothing

  pure $ currentState & ssInactivityTimer ?~ tid
