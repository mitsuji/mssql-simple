{-# LANGUAGE OverloadedStrings #-}
-- | mssql-simple: connection pools, timeouts and cancellation, messages,
-- several result sets, retries and settings for TLS and replicas.
-- The parts between "-- snippet:NAME" and "-- end" are shown on the site.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (bracket, catch, mask, onException, throwIO, try)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Pool
import Data.Text (Text)
import System.Timeout (timeout)

import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query
import Database.Tds.Message (Info (..))

import Example

-- snippet:pool
-- A pool of connections (resource-pool): at most 10, closed after 300
-- seconds unused.
newConnectionPool :: ConnectSettings -> IO (Pool Connection)
newConnectionPool settings =
  newPool $ defaultPoolConfig (connectWith settings) close 300 10

-- Use a connection of the pool. A connection stays usable after a failed
-- query or a cancelled one; drop it only when it is broken.
withConnection :: Pool Connection -> (Connection -> IO a) -> IO a
withConnection pool act = mask $ \restore -> do
  (conn, local) <- takeResource pool
  let release = do
        broken <- isBroken conn
        if broken then destroyResource pool local conn else putResource local conn
  r <- restore (act conn) `onException` release
  release
  return r
-- end

-- snippet:concurrent
-- Ten requests at once, from ten threads, through the pool.
namesOf :: Pool Connection -> [Int] -> IO [Maybe Text]
namesOf pool = mapConcurrently $ \i -> withConnection pool $ \conn -> do
  rows <- query conn "SELECT name FROM dbo.customers WHERE id = @id" ["@id" =: i]
  return $ case rows of
    [Only n] -> Just n
    _        -> Nothing
-- end

-- snippet:timeout
-- timeout (or killThread, cancel of async ...) interrupts the query: it is
-- cancelled on the server, and the connection can be used again.
slowQuery :: Connection -> IO (Maybe Int, Int)
slowQuery conn = do
  r <- timeout 1000000 $ do              -- 1 second
    _ <- execute_ conn "WAITFOR DELAY '00:00:05'"
    return 1
  [Only next] <- query_ conn "SELECT 2"
  return (r, next)
-- end

-- snippet:command-timeout
-- csCommandTimeout limits every request of the connection: ResponseTimeout
-- is thrown, and the request is cancelled.
withCommandTimeout :: ConnectSettings -> IO (Either ResponseTimeout ())
withCommandTimeout settings =
  bracket (connectWith settings { csCommandTimeout = Just 1 }) close $ \conn ->
    try $ () <$ execute_ conn "WAITFOR DELAY '00:00:05'"
-- end

-- snippet:messages
-- PRINT and other messages of the server (severity 10 or less) go to the
-- message handler of the connection; by default they are dropped.
printed :: Connection -> IO [Text]
printed conn = do
  ref <- newIORef []
  setMessageHandler conn $ \(Info _number _state _class msg _server _proc _line) ->
    modifyIORef ref (msg :)
  _ <- execute_ conn "PRINT N'step 1'; PRINT N'step 2'"
  reverse <$> readIORef ref
-- end

-- snippet:multiple
-- One batch, two result sets of different types.
customersAndCount :: Connection -> IO ([(Int, Text)], Int)
customersAndCount conn =
  queryMultiple conn
    "SELECT id, name FROM dbo.customers ORDER BY id; SELECT COUNT(*) FROM dbo.customers" [] $
    \results -> do
      cs <- nextResult results
      [Only n] <- nextResult results
      return (cs, n)
-- end

-- snippet:retry
-- Retry an operation on the transient errors of Azure SQL (failover,
-- throttling) and on network errors, as connectWith does for the login.
retrying :: Int -> IO a -> IO a
retrying n act = act `catch` \e ->
  if n > 0 && isTransientError e
    then threadDelay 2000000 >> retrying (n - 1) act
    else throwIO e
-- end

-- snippet:tls
-- A server with a certificate of a private CA, reached by an IP address,
-- with TDS 8.0 (TLS before the login; SQL Server 2022, Azure SQL).
privateServer :: ConnectSettings
privateServer = defaultConnectSettings
  { csHost = "10.0.0.5"
  , csHostNameInCertificate = Just "db.internal.example.com"
  , csCAFile = Just "/etc/ssl/private-ca.pem"
  , csEncrypt = EncryptStrict
  , csAuthentication = SqlPassword "app" "..."
  }
-- end

-- snippet:replica
-- Read-only queries on a readable secondary (Always On availability
-- groups, the Business Critical and Premium tiers of Azure SQL).
reportingSettings :: ConnectSettings -> ConnectSettings
reportingSettings settings = settings { csApplicationIntent = ReadOnly }
-- end

main :: IO ()
main = do
  s <- fromEnvironment defaultConnectSettings
    { csHost = "localhost"
    , csDatabase = "example"
    , csAuthentication = SqlPassword "sa" "<YourStrong@Passw0rd>"
    , csTrustServerCertificate = True
    }
  prepareDatabase s
  bracket (connectWith s) close $ \conn -> do
    mapM_ (\n -> execute conn "INSERT INTO dbo.customers (name) VALUES (@n)" ["@n" =: (n :: Text)])
      ["Alice", "Bob", "Carol"]
    r <- slowQuery conn
    check "timeout" (Nothing, 2) r
    m <- printed conn
    check "messages" ["step 1", "step 2"] m
    c <- customersAndCount conn
    check "result sets" ([(1, "Alice"), (2, "Bob"), (3, "Carol")], 3) c
    [Only n] <- retrying 3 (query_ conn "SELECT COUNT(*) FROM dbo.customers")
    check "retry" (3 :: Int) n
  t <- withCommandTimeout s
  check "command timeout" True (either (const True) (const False) t)
  pool <- newConnectionPool s
  ns <- namesOf pool [1 .. 10]
  check "pool" (map Just ["Alice", "Bob", "Carol"] ++ replicate 7 Nothing) ns
  let _ = (privateServer, reportingSettings)
  putStrLn "advanced-example: OK"
