{-# LANGUAGE OverloadedStrings #-}
-- | Who is making a request, and who may create boards.
--
-- Configured from the environment:
--
--   * @IAP_AUDIENCE@: in production, the app runs behind Google's
--     Identity-Aware Proxy, which signs every request with a JWT. This is the
--     JWT's expected audience, @/projects/PROJECT_NUMBER/global/backendServices/SERVICE_ID@.
--   * @AUTH_DEV_USER@: for development only, treat every request as coming
--     from this email address, or from the one in an @X-Dev-User@ header.
--     Refused with a real Cloud Storage bucket.
--   * @BOARD_CREATORS@: comma-separated email addresses of the people who
--     may create boards. Unset: nobody, or with @AUTH_DEV_USER@, everyone.
--
-- With neither @IAP_AUDIENCE@ nor @AUTH_DEV_USER@, nobody is signed in, and
-- every board is refused.
module Auth
  ( Auth (..)
  , authFromEnv
    -- * For tests
  , iapAuthenticate
  ) where

import           Control.Concurrent.MVar (modifyMVar, newMVar)
import           Control.Exception (SomeException, displayException, try)
import           Control.Lens ((&), (.~), preview)
import           Control.Monad.Except (runExceptT)
import qualified Crypto.JWT as JWT
import           Data.Aeson ((.:))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import           Data.Maybe (isJust, isNothing)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import           Data.Time.Clock (diffUTCTime, getCurrentTime)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTP
import           Network.HTTP.Types (statusCode)
import           System.Environment (lookupEnv)
import           System.IO (hPutStrLn, stderr)

import           Protocol (normalizeEmail)

data Auth = Auth
  { authDescription :: T.Text
    -- | Given a way to look up the request's headers, the user's normalized
    -- email address, or why there is none.
  , authenticate    :: (BS.ByteString -> Maybe BS.ByteString) -> IO (Either String T.Text)
  , authCanCreate   :: T.Text -> Bool
  }

authFromEnv :: IO Auth
authFromEnv = do
  audience <- nonEmptyEnv "IAP_AUDIENCE"
  devUser <- nonEmptyEnv "AUTH_DEV_USER"
  bucket <- nonEmptyEnv "BOARD_BUCKET"
  emulator <- nonEmptyEnv "STORAGE_EMULATOR_HOST"
  creators <- traverse parseCreators =<< nonEmptyEnv "BOARD_CREATORS"

  let realBucket = isJust bucket && isNothing emulator
      creatorsText = maybe "nobody" (T.intercalate ", " . S.toList) creators
      onlyCreators user = maybe False (S.member user) creators

  case (audience, devUser) of
    (Just _, Just _) ->
      fail "Set only one of IAP_AUDIENCE and AUTH_DEV_USER"
    (Just aud, Nothing) -> do
      manager <- HTTP.newTlsManager
      verify <- iapAuthenticate (fetchKeys manager) (T.pack aud)
      pure Auth
        { authDescription = "Identity-Aware Proxy; boards created by " <> creatorsText
        , authenticate = verify
        , authCanCreate = onlyCreators
        }
    (Nothing, Just dev)
      | realBucket ->
          fail "AUTH_DEV_USER is for development and can't be used with a Cloud Storage bucket"
      | otherwise -> do
          defaultUser <- maybe (fail "AUTH_DEV_USER is not an email address") pure
                           (normalizeEmail (T.pack dev))
          pure Auth
            { authDescription = "development: everyone is " <> defaultUser
                <> " unless an X-Dev-User header says otherwise; boards created by "
                <> maybe "everyone" (const creatorsText) creators
            , authenticate = \header -> pure $
                case header "X-Dev-User" of
                  Nothing -> Right defaultUser
                  Just user -> maybe (Left "X-Dev-User is not an email address") Right
                                 (normalizeEmail (decode user))
            , authCanCreate = \user -> maybe True (S.member user) creators
            }
    (Nothing, Nothing) ->
      pure Auth
        { authDescription = "not configured (set IAP_AUDIENCE): every board is refused"
        , authenticate = \_ -> pure (Left "sign-in is not configured: IAP_AUDIENCE is not set")
        , authCanCreate = const False
        }
  where
    parseCreators raw =
      fmap S.fromList . traverse parseCreator . filter (not . T.null) . map T.strip $
        T.splitOn "," (T.pack raw)
    parseCreator c =
      maybe (fail $ "BOARD_CREATORS: not an email address: " <> T.unpack c) pure (normalizeEmail c)

nonEmptyEnv :: String -> IO (Maybe String)
nonEmptyEnv name = (\v -> if v == Just "" then Nothing else v) <$> lookupEnv name

decode :: BS.ByteString -> T.Text
decode = TE.decodeUtf8With TE.lenientDecode

--------------------------------------------------------------------------------
-- Identity-Aware Proxy
--
-- IAP sends a JWT signed with ES256 in the x-goog-iap-jwt-assertion header,
-- and Google's load balancer strips that header from client requests. Checks
-- follow https://cloud.google.com/iap/docs/signed-headers-howto.

-- | The claims of IAP's JWT that the app uses.
data IapClaims = IapClaims JWT.ClaimsSet T.Text

instance JWT.HasClaimsSet IapClaims where
  claimsSet f (IapClaims claims email) = (`IapClaims` email) <$> f claims

instance Aeson.FromJSON IapClaims where
  parseJSON = Aeson.withObject "IAP claims" $ \o ->
    IapClaims <$> Aeson.parseJSON (Aeson.Object o) <*> o .: "email"

-- | Verify IAP's JWT, with keys from the given action.
iapAuthenticate :: IO JWT.JWKSet -> T.Text -> IO ((BS.ByteString -> Maybe BS.ByteString) -> IO (Either String T.Text))
iapAuthenticate fetch audience = do
  aud <- maybe (fail "IAP_AUDIENCE is not a valid JWT audience") pure
           (preview JWT.stringOrUri audience)
  let settings = JWT.defaultJWTValidationSettings (== aud)
        & JWT.issuerPredicate .~ (== "https://cloud.google.com/iap")
        & JWT.allowedSkew .~ 30
        & JWT.validationSettingsAlgorithms .~ S.singleton JWT.ES256

  -- IAP's public keys, cached. They rotate, so they are fetched again after
  -- an hour, or after a minute if a token doesn't verify with them.
  cache <- newMVar Nothing
  let keys force = modifyMVar cache $ \cached -> do
        now <- getCurrentTime
        let age (_, fetched) = diffUTCTime now fetched
        case cached of
          Just c | age c < (if force then 60 else 3600) -> pure (cached, Right (fst c))
          _ -> do
            fetched <- try fetch
            case fetched of
              Right set -> pure (Just (set, now), Right set)
              Left (e :: SomeException) -> do
                hPutStrLn stderr $ "Failed to fetch IAP keys: " <> displayException e
                -- Keep using the old keys, if any, until a fetch works.
                pure (cached, maybe (Left "no IAP keys") (Right . fst) cached)

      verify set token = runExceptT $ do
        jwt <- JWT.decodeCompact (BSL.fromStrict token)
        JWT.verifyJWT settings set (jwt :: JWT.SignedJWT)

      attempt force token = do
        set <- keys force
        case set of
          Left err -> pure (Left err)
          Right s -> verify s token >>= \case
            Right (IapClaims _ email) -> pure (Right email)
            Left (err :: JWT.JWTError) -> pure (Left (show err))

  pure $ \header ->
    case header "x-goog-iap-jwt-assertion" of
      Nothing -> pure (Left "no IAP JWT in the request")
      Just token -> do
        result <- attempt False token
        result' <- either (const (attempt True token)) (pure . Right) result
        pure $ result' >>= \email ->
          maybe (Left "the IAP JWT's email is not an email address") Right (normalizeEmail email)

fetchKeys :: HTTP.Manager -> IO JWT.JWKSet
fetchKeys manager = do
  req <- HTTP.parseRequest "https://www.gstatic.com/iap/verify/public_key-jwk"
  resp <- HTTP.httpLbs req manager
  case statusCode (HTTP.responseStatus resp) of
    200 -> either fail pure (Aeson.eitherDecode (HTTP.responseBody resp))
    code -> fail ("HTTP " <> show code)
