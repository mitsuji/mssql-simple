{-# LANGUAGE DataKinds, DerivingStrategies, FlexibleInstances, GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving, MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings, QuasiQuotes, StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell, TypeFamilies, TypeOperators, UndecidableInstances #-}
-- | persistent-mssql: entities, insert, get, select, update, delete,
-- transactions, raw SQL and migration. The parts between "-- snippet:NAME"
-- and "-- end" are shown on the site.
module Main (main) where

import Control.Exception (SomeException, try)
import Database.MSSQLServer.Query (SqlError (..))
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.Text (Text)

-- snippet:imports
import Control.Monad.Logger (runNoLoggingT)
import Database.Persist
import Database.Persist.Sql
import Database.Persist.TH
import Database.Persist.MSSQL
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

-- snippet:entity
-- The existing table dbo.customers. The key column is id (an IDENTITY);
-- created_at is left to its default, so it is not a field here.
share [mkPersist sqlSettings] [persistLowerCase|
Customer sql=customers
  name  Text
  email Text Maybe
  deriving Show
|]
-- end

-- snippet:migration-entity
-- A table made by migration: runMigration migrateNotes creates it (and
-- changes it when the entity changes).
share [mkPersist sqlSettings, mkMigrate "migrateNotes"] [persistLowerCase|
Note sql=notes
  customer CustomerId
  body     Text
  deriving Show
|]
-- end

-- snippet:connect
-- A pool of connections; runSqlPool runs the action on one of them in a
-- transaction (committed at the end, rolled back on an exception).
countCustomers :: ConnectSettings -> IO Int
countCustomers settings =
  runNoLoggingT $ withMSSQLPool settings 4 $ \pool ->
    liftIO $ runSqlPool (count ([] :: [Filter Customer])) pool
-- end

-- snippet:insert
addCustomers :: SqlPersistT IO (CustomerId, CustomerId)
addCustomers = do
  alice <- insert (Customer "Alice" (Just "alice@example.com"))
  bob <- insert (Customer "Bob" Nothing)
  return (alice, bob)
-- end

-- snippet:select-one
findCustomer :: CustomerId -> SqlPersistT IO (Maybe Customer)
findCustomer = get
-- end

-- snippet:select
-- Filters (==., !=., <., in_ <-., ...) and options (Asc, Desc, LimitTo, ...).
withEmail :: SqlPersistT IO [Entity Customer]
withEmail = selectList [CustomerEmail !=. Nothing] [Asc CustomerId]
-- end

-- snippet:update
changeEmail :: CustomerId -> Maybe Text -> SqlPersistT IO ()
changeEmail i email = update i [CustomerEmail =. email]
-- end

-- snippet:update-where
-- updateWhere / deleteWhere change all the rows that match; the Count
-- variants return how many.
clearEmails :: Text -> SqlPersistT IO Int64
clearEmails name = updateWhereCount [CustomerName ==. name] [CustomerEmail =. Nothing]
-- end

-- snippet:delete
removeCustomer :: CustomerId -> SqlPersistT IO ()
removeCustomer = delete
-- end

-- snippet:raw
-- ?? stands for the columns of the entity; ? for the parameters.
searchCustomers :: Text -> SqlPersistT IO [Entity Customer]
searchCustomers prefix =
  rawSql "SELECT ?? FROM customers WHERE name LIKE ? + N'%' ORDER BY id" [PersistText prefix]
-- end

-- snippet:migration
addNote :: CustomerId -> Text -> SqlPersistT IO NoteId
addNote c body = do
  runMigration migrateNotes
  insert (Note c body)
-- end

-- snippet:errors
-- SQL Server errors are SqlError of mssql-simple (515: NULL into a NOT NULL
-- column); the transaction of runSqlPool is rolled back.
addNameless :: ConnectionPool -> IO (Either Int ())
addNameless pool = do
  r <- try $ runSqlPool (rawExecute "INSERT INTO customers (name) VALUES (NULL)" []) pool
  return $ either (Left . sqlErrorNumber) Right r
-- end

main :: IO ()
main = do
  s <- fromEnvironment settings
  prepareDatabase s
  n0 <- countCustomers s
  check "empty" 0 n0
  runNoLoggingT $ withMSSQLPool s 4 $ \pool -> liftIO $ do
    -- snippet:run
    (alice, bob) <- runSqlPool addCustomers pool
    runSqlPool (changeEmail bob (Just "bob@example.com")) pool
    -- end
    check "keys" (1, 2) (fromSqlKey alice, fromSqlKey bob)
    Just a <- runSqlPool (findCustomer alice) pool
    check "found" ("Alice", Just "alice@example.com") (customerName a, customerEmail a)
    es <- runSqlPool withEmail pool
    check "select" ["Alice", "Bob"] (map (customerName . entityVal) es)
    rs <- runSqlPool (searchCustomers "B") pool
    check "raw" [bob] (map entityKey rs)

    -- snippet:transaction
    -- The exception rolls back the insert: Carol is not added.
    r <- try $ flip runSqlPool pool $ do
      _ <- insert (Customer "Carol" Nothing)
      liftIO (ioError (userError "abort"))
    -- end
    check "rolled back" True (either (const True) (const False) (r :: Either SomeException ()))
    n1 <- runSqlPool (count ([] :: [Filter Customer])) pool
    check "rows" 2 n1

    err <- addNameless pool
    check "error" (Left 515) err
    m <- runSqlPool (clearEmails "Alice") pool
    check "updateWhere" 1 m
    note <- runSqlPool (addNote bob "first note") pool
    check "note" 1 (fromSqlKey note)
    runSqlPool (deleteWhere [NoteCustomer ==. alice] >> removeCustomer alice) pool
    gone <- runSqlPool (findCustomer alice) pool
    check "deleted" Nothing (fmap customerName gone)
  putStrLn "persistent-example: OK"
