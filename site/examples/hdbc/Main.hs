{-# LANGUAGE OverloadedStrings #-}
-- | HDBC-mssql: connect, read, insert, update, delete and transactions.
-- The parts between "-- snippet:NAME" and "-- end" are shown on the site.
module Main (main) where

import Control.Exception (bracket)
import Data.Text (Text)

-- snippet:imports
import Database.HDBC
import Database.HDBC.MSSQL
-- end

import Example

-- snippet:settings
settings :: ConnectSettings
settings = defaultConnectSettings
  { csHost = "localhost"
  , csDatabase = "example"
  , csAuthentication = SqlPassword "sa" "<YourStrong@Passw0rd>"
  , csTrustServerCertificate = True   -- development only
  }
-- end

-- snippet:connect
-- The connection is in a transaction from the first statement on
-- (SET IMPLICIT_TRANSACTIONS ON): commit, also after reading, or the
-- transaction stays open. disconnect rolls back what is not committed.
countCustomers :: ConnectSettings -> IO Int
countCustomers settings =
  bracket (connectMSSQL settings) disconnect $ \conn -> do
    [[n]] <- quickQuery' conn "SELECT COUNT(*) FROM dbo.customers" []
    commit conn
    return (fromSql n)
-- end

-- snippet:record
data Customer = Customer
  { customerId    :: Int
  , customerName  :: Text
  , customerEmail :: Maybe Text      -- SqlNull is Nothing
  } deriving (Show)

toCustomer :: [SqlValue] -> Customer
toCustomer [i, n, e] = Customer (fromSql i) (fromSql n) (fromSql e)
toCustomer row = error ("unexpected row: " ++ show row)
-- end

-- snippet:select
-- Parameters are ? in the SQL, given in order as SqlValues (toSql).
searchCustomers :: Connection -> Text -> IO [Customer]
searchCustomers conn prefix = do
  rows <- quickQuery' conn
    "SELECT id, name, email FROM dbo.customers WHERE name LIKE ? + N'%' ORDER BY id"
    [toSql prefix]
  return (map toCustomer rows)
-- end

-- snippet:select-one
findCustomer :: Connection -> Int -> IO (Maybe Customer)
findCustomer conn i = do
  rows <- quickQuery' conn
    "SELECT id, name, email FROM dbo.customers WHERE id = ?" [toSql i]
  return $ case rows of
    [row] -> Just (toCustomer row)
    _     -> Nothing
-- end

-- snippet:stream
-- A prepared statement: execute it, then fetch the rows one by one. They
-- are read from the server as they are fetched.
withEmail :: Connection -> IO [Text]
withEmail conn = do
  stmt <- prepare conn "SELECT email FROM dbo.customers WHERE email IS NOT NULL ORDER BY id"
  _ <- execute stmt []
  let loop :: [Text] -> IO [Text]
      loop acc = do
        r <- fetchRow stmt
        case r of
          Just [e] -> loop (fromSql e : acc)
          _        -> return (reverse acc)
  loop []
-- end

-- snippet:insert
-- OUTPUT INSERTED.id returns the generated IDENTITY value as a row.
addCustomer :: Connection -> Text -> Maybe Text -> IO Int
addCustomer conn name email = do
  [[i]] <- quickQuery' conn
    "INSERT INTO dbo.customers (name, email) OUTPUT INSERTED.id VALUES (?, ?)"
    [toSql name, toSql email]
  return (fromSql i)
-- end

-- snippet:update
-- run returns the number of rows affected.
changeEmail :: Connection -> Int -> Maybe Text -> IO Integer
changeEmail conn i email =
  run conn "UPDATE dbo.customers SET email = ? WHERE id = ?" [toSql email, toSql i]
-- end

-- snippet:delete
removeCustomer :: Connection -> Int -> IO Integer
removeCustomer conn i =
  run conn "DELETE FROM dbo.customers WHERE id = ?" [toSql i]
-- end

-- snippet:last-insert-id
-- With optLastInsertId, lastInsertId is the IDENTITY value of the last
-- INSERT: for INSERTs written without OUTPUT (or generated, as by HRR).
addAndGetId :: ConnectSettings -> Text -> IO (Maybe Integer)
addAndGetId settings name =
  bracket (connectMSSQLWith defaultOptions { optLastInsertId = True } settings) disconnect $ \conn -> do
    _ <- run conn "INSERT INTO dbo.customers (name) VALUES (?)" [toSql name]
    i <- lastInsertId conn
    commit conn
    return i
-- end

-- snippet:transaction
-- withTransaction (of HDBC) commits when the action returns and rolls
-- back when it throws.
addTwo :: Connection -> IO (Int, Int)
addTwo conn = withTransaction conn $ \conn -> do
  a <- addCustomer conn "Carol" Nothing
  b <- addCustomer conn "Dave" (Just "dave@example.com")
  return (a, b)
-- end

-- snippet:autocommit
-- With optAutoCommit, each statement is committed on its own;
-- inTransaction runs several in one transaction.
autoCommitted :: ConnectSettings -> IO Integer
autoCommitted settings =
  bracket (connectMSSQLWith defaultOptions { optAutoCommit = True } settings) disconnect $ \conn -> do
    n <- run conn "UPDATE dbo.customers SET email = NULL WHERE name = ?" [toSql ("Frank" :: Text)]
    inTransaction conn $ \conn -> do
      _ <- run conn "INSERT INTO dbo.customers (name) VALUES (?)" [toSql ("Grace" :: Text)]
      _ <- run conn "INSERT INTO dbo.customers (name) VALUES (?)" [toSql ("Heidi" :: Text)]
      return n
-- end

-- snippet:errors
-- Errors are SqlError; seNativeError is the number of the SQL Server error
-- (515: NULL into a NOT NULL column). After an error in a transaction,
-- roll back.
addNameless :: Connection -> IO (Either Int Integer)
addNameless conn =
  handleSql (\e -> rollback conn >> return (Left (seNativeError e))) $
    Right <$> run conn "INSERT INTO dbo.customers (name) VALUES (?)" [SqlNull]
-- end

main :: IO ()
main = do
  s <- fromEnvironment settings
  prepareDatabase s
  n0 <- countCustomers s
  check "empty" 0 n0
  bracket (connectMSSQL s) disconnect $ \conn -> do
    alice <- addCustomer conn "Alice" (Just "alice@example.com")
    bob <- addCustomer conn "Bob" Nothing
    commit conn
    check "ids" (1, 2) (alice, bob)

    Just c <- findCustomer conn alice
    check "found" ("Alice", Just "alice@example.com") (customerName c, customerEmail c)
    none <- findCustomer conn 99
    check "not found" Nothing (fmap customerName none)
    cs <- searchCustomers conn "B"
    check "search" ["Bob"] (map customerName cs)

    n <- changeEmail conn bob (Just "bob@example.com")
    d <- removeCustomer conn alice
    commit conn
    check "updated, deleted" (1, 1) (n, d)

    ids <- addTwo conn
    check "transaction" (3, 4) ids
    es <- withEmail conn
    commit conn
    check "stream" ["bob@example.com", "dave@example.com"] es

    i <- addAndGetId s "Eve"
    check "lastInsertId" (Just 5) i
    e <- addNameless conn
    check "error" (Left 515) e
    m <- autoCommitted s
    check "autocommit" 0 m
    all' <- searchCustomers conn ""
    commit conn
    check "rows" ["Bob", "Carol", "Dave", "Eve", "Grace", "Heidi"] (map customerName all')
  putStrLn "hdbc-example: OK"
