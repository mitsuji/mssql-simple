{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- |
-- Microsoft Entra ID (Azure AD) access tokens for "Database.MSSQLServer.Connection".
--
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Entra
-- >
-- > main = do
-- >   auth <- entraAuthentication defaultCredential
-- >   conn <- connectWith defaultConnectSettings { csHost = "myserver.database.windows.net"
-- >                                              , csDatabase = "mydb"
-- >                                              , csAuthentication = auth
-- >                                              }
--
-- On Azure Container Apps / App Service, 'defaultCredential' uses the managed
-- identity of the app (set @AZURE_CLIENT_ID@ to use a user-assigned identity).
module Database.MSSQLServer.Entra
  ( -- * Tokens
    Token(..)
  , TokenSource(..)
  , EntraError(..)
  , sqlResource
    -- * Sources
  , defaultCredential
  , managedIdentity
  , appServiceManagedIdentity
  , imdsManagedIdentity
  , workloadIdentity
  , clientSecret
  , azureCli
  , chain
    -- * Caching
  , cachedToken
  , entraAuthentication
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (when)
import Data.Aeson ((.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LB
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, NominalDiffTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (getGlobalManager)
import Network.HTTP.Types (statusCode)
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Text.Read (readMaybe)

import Database.MSSQLServer.Connection (Authentication(..))


-- | An access token and its expiry.
data Token = Token { tokenValue :: !T.Text
                   , tokenExpiresAt :: !UTCTime
                   }

instance Show Token where
  show t = "Token <hidden> (expires at " <> show (tokenExpiresAt t) <> ")"

-- | Something that can get a token for a resource (e.g. 'sqlResource').
newtype TokenSource = TokenSource { getToken :: T.Text -> IO Token }

data EntraError = EntraError String
                deriving (Show)
instance Exception EntraError

-- | The resource of Azure SQL Database / Azure SQL Managed Instance / Fabric.
sqlResource :: T.Text
sqlResource = "https://database.windows.net/"


-- | Try the sources in order; the first one that succeeds is used (and
-- remembered for later calls).
chain :: [(String, IO (Maybe TokenSource))] -> TokenSource
chain sources = TokenSource $ \resource -> go [] sources resource
  where
    go errs [] _ = throwIO $ EntraError $ "no credential succeeded:\n" <> unlines (reverse errs)
    go errs ((name, mk):rest) resource = do
      msrc <- try mk
      case msrc of
        Left (e :: SomeException) -> go ((name <> ": " <> show e) : errs) rest resource
        Right Nothing -> go ((name <> ": not available") : errs) rest resource
        Right (Just src) -> do
          r <- try (getToken src resource)
          case r of
            Right t -> return t
            Left (e :: SomeException) -> go ((name <> ": " <> show e) : errs) rest resource

-- | Like DefaultAzureCredential of the Azure SDKs:
--
-- 1. client secret (@AZURE_TENANT_ID@, @AZURE_CLIENT_ID@, @AZURE_CLIENT_SECRET@)
-- 2. workload identity (@AZURE_FEDERATED_TOKEN_FILE@, e.g. AKS)
-- 3. managed identity (App Service / Container Apps / Functions, or VM / AKS IMDS);
--    @AZURE_CLIENT_ID@ selects a user-assigned identity
-- 4. Azure CLI (@az login@, for development)
defaultCredential :: TokenSource
defaultCredential = chain
  [ ("client secret", do
        mt <- lookupEnv "AZURE_TENANT_ID"
        mc <- lookupEnv "AZURE_CLIENT_ID"
        ms <- lookupEnv "AZURE_CLIENT_SECRET"
        return $ clientSecret <$> (T.pack <$> mt) <*> (T.pack <$> mc) <*> (T.pack <$> ms))
  , ("workload identity", do
        mf <- lookupEnv "AZURE_FEDERATED_TOKEN_FILE"
        return $ const workloadIdentity <$> mf)
  , ("managed identity", do
        mc <- lookupEnv "AZURE_CLIENT_ID"
        return $ Just $ managedIdentity (T.pack <$> mc))
  , ("azure cli", return $ Just azureCli)
  ]


-- | The managed identity of the Azure resource the program runs on. The
-- argument is the client ID of a user-assigned identity (Nothing: the
-- system-assigned identity).
--
-- Uses @IDENTITY_ENDPOINT@ / @IDENTITY_HEADER@ when set (App Service,
-- Container Apps, Functions), otherwise the instance metadata service (VM,
-- VM scale sets, AKS).
managedIdentity :: Maybe T.Text -> TokenSource
managedIdentity clientId = TokenSource $ \resource -> do
  me <- lookupEnv "IDENTITY_ENDPOINT"
  mh <- lookupEnv "IDENTITY_HEADER"
  case (me, mh) of
    (Just e, Just h) -> getToken (appServiceManagedIdentity e (BC.pack h) clientId) resource
    _ -> getToken (imdsManagedIdentity clientId) resource

-- | App Service / Container Apps / Functions managed identity endpoint.
appServiceManagedIdentity :: String -> BC.ByteString -> Maybe T.Text -> TokenSource
appServiceManagedIdentity endpoint header clientId = TokenSource $ \resource -> do
  req0 <- parseRequest endpoint
  let req = setQueryString ([ ("api-version", Just "2019-08-01")
                            , ("resource", Just (TE.encodeUtf8 resource)) ]
                            <> [ ("client_id", Just (TE.encodeUtf8 c)) | Just c <- [clientId] ])
            req0 { requestHeaders = [("X-IDENTITY-HEADER", header)] }
  withRetry $ requestJson req parseManagedIdentityToken

-- | Azure Instance Metadata Service (VM, VM scale sets, AKS).
imdsManagedIdentity :: Maybe T.Text -> TokenSource
imdsManagedIdentity clientId = TokenSource $ \resource -> do
  req0 <- parseRequest "http://169.254.169.254/metadata/identity/oauth2/token"
  let req = setQueryString ([ ("api-version", Just "2018-02-01")
                            , ("resource", Just (TE.encodeUtf8 resource)) ]
                            <> [ ("client_id", Just (TE.encodeUtf8 c)) | Just c <- [clientId] ])
            req0 { requestHeaders = [("Metadata", "true")]
                 , responseTimeout = responseTimeoutMicro 5000000 }
  -- IMDS is not reachable outside Azure: fail fast
  r <- timeout 6000000 $ withRetry $ requestJson req parseManagedIdentityToken
  maybe (throwIO $ EntraError "IMDS did not answer") return r

-- | access_token and expires_on (seconds since the epoch, a string or a number)
parseManagedIdentityToken :: A.Value -> A.Parser (IO Token)
parseManagedIdentityToken = A.withObject "token" $ \o -> do
  tok <- o .: "access_token"
  expOn <- o .: "expires_on"
  secs <- case expOn of
    A.String s | Just n <- readMaybe (T.unpack s) -> return (n :: Integer)
    A.Number n -> return (truncate n)
    _ -> fail "expires_on"
  return $ return $ Token tok (posixSecondsToUTCTime (fromIntegral secs))


-- | Workload identity federation (AKS workload identity, GitHub Actions
-- OIDC written to a file, ...): @AZURE_TENANT_ID@, @AZURE_CLIENT_ID@,
-- @AZURE_FEDERATED_TOKEN_FILE@ and optionally @AZURE_AUTHORITY_HOST@.
workloadIdentity :: TokenSource
workloadIdentity = TokenSource $ \resource -> do
  tenant <- env "AZURE_TENANT_ID"
  client <- env "AZURE_CLIENT_ID"
  file <- env "AZURE_FEDERATED_TOKEN_FILE"
  assertion <- BC.strip <$> BC.readFile file -- re-read every time: the file is rotated
  clientCredentials (T.pack tenant) (T.pack client)
    [ ("client_assertion_type", "urn:ietf:params:oauth:client-assertion-type:jwt-bearer")
    , ("client_assertion", assertion) ] resource
  where
    env n = lookupEnv n >>= maybe (throwIO $ EntraError $ n <> " is not set") return

-- | Service principal with a client secret: tenant ID, client ID, secret.
clientSecret :: T.Text -> T.Text -> T.Text -> TokenSource
clientSecret tenant client secret = TokenSource $
  clientCredentials tenant client [("client_secret", TE.encodeUtf8 secret)]

clientCredentials :: T.Text -> T.Text -> [(BC.ByteString, BC.ByteString)] -> T.Text -> IO Token
clientCredentials tenant client creds resource = do
  authority <- fromMaybe "https://login.microsoftonline.com/" <$> lookupEnv "AZURE_AUTHORITY_HOST"
  let authority' = if last authority == '/' then authority else authority <> "/"
  req0 <- parseRequest $ authority' <> T.unpack tenant <> "/oauth2/v2.0/token"
  let scope = (if T.isSuffixOf "/" resource then resource else resource <> "/") <> ".default"
      req = urlEncodedBody ([ ("client_id", TE.encodeUtf8 client)
                            , ("scope", TE.encodeUtf8 scope)
                            , ("grant_type", "client_credentials") ] <> creds) req0
  now <- getCurrentTime
  withRetry $ requestJson req $ A.withObject "token" $ \o -> do
    tok <- o .: "access_token"
    expIn <- o .: "expires_in" :: A.Parser Integer
    return $ return $ Token tok (addUTCTime (fromIntegral expIn) now)


-- | The Azure CLI (@az account get-access-token@). For development.
azureCli :: TokenSource
azureCli = TokenSource $ \resource -> do
  r <- try $ readProcessWithExitCode "az" ["account", "get-access-token", "--resource", T.unpack resource, "--output", "json"] ""
  case r of
    Left (e :: IOException) -> throwIO $ EntraError $ "azure cli: " <> show e
    Right (ExitFailure _, _, err) -> throwIO $ EntraError $ "azure cli: " <> err
    Right (ExitSuccess, out, _) ->
      case A.eitherDecode (LB.fromStrict (BC.pack out)) >>= A.parseEither p of
        Left e -> throwIO $ EntraError $ "azure cli: " <> e
        Right t -> return t
  where
    p = A.withObject "token" $ \o -> do
      tok <- o .: "accessToken"
      expOn <- o .:? "expires_on" -- az >= 2.54
      case expOn of
        Just (n :: Integer) -> return $ Token tok (posixSecondsToUTCTime (fromIntegral n))
        Nothing -> fail "expires_on is missing (update the Azure CLI)"


requestJson :: Request -> (A.Value -> A.Parser (IO Token)) -> IO Token
requestJson req p = do
  mgr <- getGlobalManager
  res <- httpLbs req mgr
  let code = statusCode (responseStatus res)
  when (code /= 200) $
    throwIO $ HttpStatus code (take 500 $ BC.unpack $ LB.toStrict $ responseBody res)
  case A.eitherDecode (responseBody res) >>= A.parseEither p of
    Left e -> throwIO $ EntraError $ "unexpected token response: " <> e
    Right act -> act

data HttpStatus = HttpStatus Int String
                deriving (Show)
instance Exception HttpStatus

-- | Retry 429 / 5xx and connection errors (the managed identity endpoint may
-- not be ready right after the container starts).
withRetry :: IO a -> IO a
withRetry act = go (0 :: Int)
  where
    go n = do
      r <- try act
      case r of
        Right x -> return x
        Left e | n < 3 && transient e -> threadDelay (500000 * 2 ^ n) >> go (n + 1)
               | otherwise -> throwIO e
    transient e
      | Just (HttpStatus c _) <- fromException e = c == 429 || c >= 500
      | Just (_ :: HttpException) <- fromException e = True
      | otherwise = False


-- | Cache the token of a resource; a new token is requested 5 minutes before
-- the cached one expires. Safe to share between threads.
cachedToken :: TokenSource -> T.Text -> IO (IO T.Text)
cachedToken src resource = do
  var <- newMVar Nothing
  return $ modifyMVar var $ \cached -> do
    now <- getCurrentTime
    case cached of
      Just t | addUTCTime margin now < tokenExpiresAt t -> return (cached, tokenValue t)
      _ -> do t <- getToken src resource
              return (Just t, tokenValue t)
  where
    margin = 300 :: NominalDiffTime

-- | 'AccessToken' authentication for Azure SQL with a cached token.
entraAuthentication :: TokenSource -> IO Authentication
entraAuthentication src = AccessToken <$> cachedToken src sqlResource
