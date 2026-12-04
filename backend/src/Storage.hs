-- | Where boards are saved: a Google Cloud Storage bucket in production, a
-- local directory in development.
--
-- Configured from the environment:
--
--   * @BOARD_BUCKET@: save boards as @boards/<name>.json@ in this GCS bucket,
--     authenticating with the pod's Workload Identity through the GKE
--     metadata server.
--   * @STORAGE_EMULATOR_HOST@: with @BOARD_BUCKET@, talk to a GCS emulator
--     (such as fake-gcs-server) at this host instead, without credentials.
--   * @BOARD_DIR@: without @BOARD_BUCKET@, save boards as files in this
--     directory (default: the working directory).
module Storage
  ( Store (..)
  , StorageError (..)
  , storeFromEnv
  ) where

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.MVar (newMVar, modifyMVar)
import           Control.Exception (Exception, displayException, throwIO, try)
import           Data.Aeson ((.:))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import           Data.List (isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time.Clock (addUTCTime, getCurrentTime)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTP
import           Network.HTTP.Types (statusCode, urlEncode)
import           System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import           System.Environment (lookupEnv)
import           System.FilePath ((</>))

data Store = Store
  { storeDescription :: T.Text
    -- | The saved board, or 'Nothing' if there is none. Throws
    -- 'StorageError' on any other failure, so that a board that could not be
    -- read is never mistaken for a new one and overwritten.
  , storeLoad :: T.Text -> IO (Maybe BSL.ByteString)
    -- | Replace the saved board. Throws 'StorageError' on failure.
  , storeSave :: T.Text -> BSL.ByteString -> IO ()
  }

newtype StorageError = StorageError String
  deriving stock Show

instance Exception StorageError

storeFromEnv :: IO Store
storeFromEnv = do
  bucket <- nonEmptyEnv "BOARD_BUCKET"
  case bucket of
    Just b -> gcsStore (T.pack b)
    Nothing -> localStore . maybe "." id =<< nonEmptyEnv "BOARD_DIR"

nonEmptyEnv :: String -> IO (Maybe String)
nonEmptyEnv name = (\v -> if v == Just "" then Nothing else v) <$> lookupEnv name

--------------------------------------------------------------------------------
-- Local directory

localStore :: FilePath -> IO Store
localStore dir = do
  createDirectoryIfMissing True dir
  pure Store
    { storeDescription = "directory " <> T.pack dir
    , storeLoad = \board -> do
        let file = boardFile board
        exists <- doesFileExist file
        if exists
          then Just . BSL.fromStrict <$> BS.readFile file
          else pure Nothing
    , storeSave = \board bytes -> do
        -- Write a temporary file and rename it over the old one, so a crash
        -- mid-write never leaves a truncated board behind.
        let file = boardFile board
            tmp = file <> ".tmp"
        BSL.writeFile tmp bytes
        renameFile tmp file
    }
  where
    -- Percent-encode the name: board names come from the URL and must not be
    -- able to reach outside the directory.
    boardFile board =
      dir </> "saved-state-" <> BSC.unpack (urlEncode True (TE.encodeUtf8 board)) <> ".json"

--------------------------------------------------------------------------------
-- Google Cloud Storage (JSON API)

gcsStore :: T.Text -> IO Store
gcsStore bucket = do
  manager <- HTTP.newTlsManager
  emulator <- nonEmptyEnv "STORAGE_EMULATOR_HOST"
  (baseUrl, authorize) <- case emulator of
    Just host -> pure (withScheme host, pure)
    Nothing -> do
      getToken <- metadataToken manager
      let addToken req = do
            token <- getToken
            pure req { HTTP.requestHeaders =
                         ("Authorization", "Bearer " <> TE.encodeUtf8 token)
                           : HTTP.requestHeaders req }
      pure ("https://storage.googleapis.com", addToken)

  let send what req = withRetries what $ (`HTTP.httpLbs` manager) =<< authorize req
      objectName board = "boards/" <> board <> ".json"
      enc = BSC.unpack . urlEncode True . TE.encodeUtf8

  pure Store
    { storeDescription = "GCS bucket " <> bucket <> maybe "" (\h -> " at emulator " <> T.pack h) emulator
    , storeLoad = \board -> do
        req <- HTTP.parseRequest $
          baseUrl <> "/storage/v1/b/" <> enc bucket <> "/o/" <> enc (objectName board) <> "?alt=media"
        resp <- send ("load " <> T.unpack board) req
        case statusCode (HTTP.responseStatus resp) of
          200 -> pure (Just (HTTP.responseBody resp))
          404 -> pure Nothing
          code -> throwIO . StorageError $ "load " <> T.unpack board <> ": HTTP " <> show code
    , storeSave = \board bytes -> do
        -- A single-request media upload replaces the object atomically.
        req <- HTTP.parseRequest $
          "POST " <> baseUrl <> "/upload/storage/v1/b/" <> enc bucket
            <> "/o?uploadType=media&name=" <> enc (objectName board)
        resp <- send ("save " <> T.unpack board) req
          { HTTP.requestBody = HTTP.RequestBodyLBS bytes
          , HTTP.requestHeaders = [("Content-Type", "application/json")]
          }
        case statusCode (HTTP.responseStatus resp) of
          200 -> pure ()
          code -> throwIO . StorageError $ "save " <> T.unpack board <> ": HTTP " <> show code
    }
  where
    withScheme host
      | "://" `isInfixOf` host = host
      | otherwise = "http://" <> host

-- | An access token for the pod's service account, from the GKE metadata
-- server (Workload Identity). Cached until a minute before it expires.
metadataToken :: HTTP.Manager -> IO (IO T.Text)
metadataToken manager = do
  cache <- newMVar Nothing
  pure $ modifyMVar cache $ \cached -> do
    now <- getCurrentTime
    case cached of
      Just (token, expiry) | addUTCTime 60 now < expiry -> pure (cached, token)
      _ -> do
        req <- HTTP.parseRequest
          "http://metadata.google.internal/computeMetadata/v1/instance/service-accounts/default/token"
        resp <- withRetries "fetch access token" $
          HTTP.httpLbs req { HTTP.requestHeaders = [("Metadata-Flavor", "Google")] } manager
        let parseToken = Aeson.withObject "token" $ \o ->
              (,) <$> o .: "access_token" <*> o .: "expires_in"
        case Aeson.parseEither parseToken =<< Aeson.eitherDecode (HTTP.responseBody resp) of
          Right (token, seconds) | statusCode (HTTP.responseStatus resp) == 200 ->
            pure (Just (token, addUTCTime (fromInteger seconds) now), token)
          _ -> throwIO . StorageError $
            "fetch access token: HTTP " <> show (statusCode (HTTP.responseStatus resp))

-- | Run a request, retrying network errors, 429 and 5xx responses with
-- exponential backoff.
withRetries :: String -> IO (HTTP.Response BSL.ByteString) -> IO (HTTP.Response BSL.ByteString)
withRetries what request = go 1
  where
    attempts = 4 :: Int
    go attempt = do
      result <- try request
      case result of
        Right resp | not (transient resp) -> pure resp
        _ | attempt < attempts -> do
          threadDelay (250000 * 2 ^ attempt)
          go (attempt + 1)
        Right resp -> throwIO . StorageError $
          what <> ": HTTP " <> show (statusCode (HTTP.responseStatus resp))
        Left (e :: HTTP.HttpException) -> throwIO . StorageError $
          what <> ": " <> displayException e
    transient resp = let code = statusCode (HTTP.responseStatus resp)
                      in code == 429 || code >= 500
