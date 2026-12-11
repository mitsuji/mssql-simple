{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
-- | mssql-simple: connect, read, insert, update, delete and a transaction.
-- The parts between "-- snippet:NAME" and "-- end" are shown on the site.
module Main (main) where

import Control.Exception (bracket, try)
import Data.Int (Int32, Int64)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)

-- snippet:imports
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query
-- end

import Example

-- snippet:settings
settings :: ConnectSettings
settings = defaultConnectSettings
  { csHost = "localhost"
  , csDatabase = "example"
  , csAuthentication = SqlPassword "sa" "<YourStrong@Passw0rd>"
    -- a development server with a self-signed certificate; in production,
    -- leave it False (the default) and set csCAFile if needed
  , csTrustServerCertificate = True
  }
-- end

-- snippet:connect
-- connectWith opens an encrypted connection (TLS) and validates the
-- server certificate; bracket closes it even when the action throws.
countCustomers :: ConnectSettings -> IO Int
countCustomers settings =
  bracket (connectWith settings) close $ \conn -> do
    [Only n] <- query_ conn "SELECT COUNT(*) FROM dbo.customers"
    return n
-- end

-- snippet:record
data Customer = Customer
  { customerId    :: Int
  , customerName  :: Text
  , customerEmail :: Maybe Text      -- a NULL column is Nothing
  , createdAt     :: UTCTime
  } deriving (Show, Generic, FromRow) -- columns by position
-- end

-- snippet:by-name
-- Columns matched by the names of the fields, in any order; other columns
-- are ignored.
data Contact = Contact { email :: Maybe Text, name :: Text }
  deriving (Show, Generic)
instance FromRow Contact where
  fromRow = genericFromRowByName

contacts :: Connection -> IO [Contact]
contacts conn = query_ conn "SELECT * FROM dbo.customers ORDER BY id"
-- end

-- snippet:fold
-- fold processes the rows as they arrive: only a few packets are in
-- memory, however large the result is.
countWithEmail :: Connection -> IO Int
countWithEmail conn =
  fold conn "SELECT email FROM dbo.customers" [] 0 $ \n (Only e) ->
    return $ case (e :: Maybe Text) of
      Just _  -> n + 1
      Nothing -> n
-- end

-- snippet:errors
-- Errors of the server are thrown as SqlError (515: NULL into a NOT NULL
-- column); the connection stays usable.
addNameless :: Connection -> IO (Either SqlError Int)
addNameless conn = try $ do
  [Only i] <- query conn
    "INSERT INTO dbo.customers (name) OUTPUT INSERTED.id VALUES (@name)"
    ["@name" =: (Nothing :: Maybe Text)]
  return i
-- end

-- snippet:insert
-- OUTPUT INSERTED.id returns the generated IDENTITY value as a row.
addCustomer :: Connection -> Text -> Maybe Text -> IO Int
addCustomer conn name email = do
  [Only i] <- query conn
    "INSERT INTO dbo.customers (name, email) OUTPUT INSERTED.id VALUES (@name, @email)"
    ["@name" =: name, "@email" =: email]
  return i
-- end

-- snippet:select-one
findCustomer :: Connection -> Int -> IO (Maybe Customer)
findCustomer conn i = do
  rows <- query conn
    "SELECT id, name, email, created_at FROM dbo.customers WHERE id = @id"
    ["@id" =: i]
  return $ case rows of
    [c] -> Just c
    _   -> Nothing
-- end

-- snippet:select
searchCustomers :: Connection -> Text -> IO [Customer]
searchCustomers conn prefix =
  query conn
    "SELECT id, name, email, created_at FROM dbo.customers \
    \WHERE name LIKE @prefix + N'%' ORDER BY id"
    ["@prefix" =: prefix]
-- end

-- snippet:update
-- execute returns the number of rows affected.
changeEmail :: Connection -> Int -> Maybe Text -> IO Int64
changeEmail conn i email =
  execute conn
    "UPDATE dbo.customers SET email = @email WHERE id = @id"
    ["@id" =: i, "@email" =: email]
-- end

-- snippet:delete
removeCustomer :: Connection -> Int -> IO Int64
removeCustomer conn i =
  execute conn "DELETE FROM dbo.customers WHERE id = @id" ["@id" =: i]
-- end

-- snippet:transaction
-- Both rows or neither: withTransaction commits when the action returns
-- and rolls back when it throws.
addTwo :: Connection -> IO (Int, Int)
addTwo conn = withTransaction conn $ do
  a <- addCustomer conn "Carol" Nothing
  b <- addCustomer conn "Dave" (Just "dave@example.com")
  return (a, b)
-- end

-- snippet:proc-output
-- callProc_ calls a procedure by name. output marks an output parameter
-- (with its type and initial value); outputValue reads it, returnStatus
-- the value of RETURN.
addCustomerProc :: Connection -> Text -> Maybe Text -> IO (Either Int Int32)
addCustomerProc conn name email = do
  out <- callProc_ conn "dbo.add_customer"
    ["@name" =: name, "@email" =: email, output "@id" (0 :: Int32)]
  case returnStatus out of
    Just 0 -> Right <$> outputValue out "@id"
    st     -> return (Left (maybe (-1) id st))
-- end

-- snippet:proc-results
-- callProc passes the result sets to a function; nextResult reads the next
-- one, as rows of its type.
customersOfDomain :: Connection -> Text -> IO ([Customer], Int)
customersOfDomain conn domain = do
  ((cs, [Only n]), _) <- callProc conn "dbo.customers_of_domain" ["@domain" =: domain] $
    \results -> (,) <$> nextResult results <*> nextResult results
  return (cs, n)
-- end

-- snippet:proc-tvp
-- A table-valued parameter: tvp with the name of the table type and the
-- rows (tuples, Only, or records deriving ToRow).
customersByIds :: Connection -> [Int32] -> IO [Customer]
customersByIds conn ids = do
  (cs, _) <- callProc conn "dbo.customers_by_ids" ["@ids" =: tvp "dbo.id_list" (map Only ids)] nextResult
  return cs
-- end

-- snippet:bulk
-- Bulk load: many rows in one request, much faster than INSERT statements.
-- The columns to fill are named; the others (id, created_at) get their
-- default. The values are converted to the types of the columns.
importCustomers :: Connection -> [(Text, Maybe Text)] -> IO Int64
importCustomers conn rows =
  bulkInsert conn "dbo.customers" ["name", "email"] rows
-- end

-- | Create the procedures of procedures.sql (its batches are separated by GO).
createProcedures :: Connection -> IO ()
createProcedures conn = do
  sql <- T.readFile "simple/procedures.sql"
  let batches = filter (not . T.null . T.strip) (T.splitOn "\nGO\n" (sql <> "\n"))
  mapM_ (execute_ conn) batches

main :: IO ()
main = do
  s <- fromEnvironment settings
  prepareDatabase s
  n0 <- countCustomers s
  check "empty" 0 n0
  bracket (connectWith s) close $ \conn -> do
    alice <- addCustomer conn "Alice" (Just "alice@example.com")
    bob <- addCustomer conn "Bob" Nothing
    check "ids" (1, 2) (alice, bob)

    Just c <- findCustomer conn alice
    check "found" ("Alice", Just "alice@example.com") (customerName c, customerEmail c)
    none <- findCustomer conn 99
    check "not found" Nothing (fmap customerName none)
    cs <- searchCustomers conn "B"
    check "search" ["Bob"] (map customerName cs)

    n <- changeEmail conn bob (Just "bob@example.com")
    check "updated" 1 n
    Just b <- findCustomer conn bob
    check "new email" (Just "bob@example.com") (customerEmail b)

    d <- removeCustomer conn alice
    check "deleted" 1 d

    ids <- addTwo conn
    check "transaction" (3, 4) ids
    -- a failed transaction leaves nothing
    r <- try $ withTransaction conn $ do
      _ <- addCustomer conn "Eve" Nothing
      _ <- execute_ conn "THROW 50000, N'something went wrong', 1"
      return ()
    check "rolled back" True (either (\e -> const True (e :: SqlError)) (const False) r)
    all' <- searchCustomers conn ""
    check "rows" ["Bob", "Carol", "Dave"] (map customerName all')

    cs' <- contacts conn
    check "by name" [("Bob", Just "bob@example.com"), ("Carol", Nothing)] (take 2 [ (name c', email c') | c' <- cs' ])
    m <- countWithEmail conn
    check "fold" 2 m
    e <- addNameless conn
    check "error" (Left 515) (either (Left . sqlErrorNumber) Right e)

    createProcedures conn
    frank <- addCustomerProc conn "Frank" (Just "frank@example.org")
    dup <- addCustomerProc conn "Frank" Nothing
    check "procedure" (Right 7, Left 1) (frank, dup)
    (cs'', k) <- customersOfDomain conn "example.com"
    check "result sets" (["Bob", "Dave"], 2) (map customerName cs'', k)
    byIds <- customersByIds conn [2, 7, 99]
    check "tvp" ["Bob", "Frank"] (map customerName byIds)

    k <- importCustomers conn [ ("User " <> T.pack (show i), Nothing) | i <- [1 .. 1000 :: Int] ]
    check "bulk" 1000 k
    users <- searchCustomers conn "User "
    check "bulk rows" 1000 (length users)
  putStrLn "simple-example: OK"
