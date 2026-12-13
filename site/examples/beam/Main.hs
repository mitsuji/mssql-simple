{-# LANGUAGE DeriveAnyClass, DeriveGeneric, FlexibleContexts, OverloadedStrings #-}
{-# LANGUAGE FlexibleInstances, StandaloneDeriving, TypeFamilies, TypeApplications #-}
-- | beam-mssql: tables, select, joins, aggregates, insert, update, delete,
-- upsert, transactions and beam-migrate. The parts between "-- snippet:NAME"
-- and "-- end" are shown on the site.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.Int (Int32)
import Data.Text (Text)
import Data.Time (LocalTime)

-- snippet:imports
import Database.Beam
import Database.Beam.Backend.SQL.BeamExtensions
import Database.Beam.MSSQL
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query (withTransaction)
-- end
-- snippet:imports-migrate
import Database.Beam.Migrate
import Database.Beam.MSSQL.Migrate (nvarcharMax)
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

-- snippet:table
-- The existing table dbo.customers: a record with a type parameter f.
-- C f a is the type of a column (a value, an expression in a query, ...).
data CustomerT f = Customer
  { customerId        :: C f (SqlSerial Int32)  -- IDENTITY
  , customerName      :: C f Text
  , customerEmail     :: C f (Maybe Text)
  , customerCreatedAt :: C f LocalTime          -- datetime2
  } deriving (Generic, Beamable)

type Customer = CustomerT Identity
deriving instance Show (CustomerT Identity)

instance Table CustomerT where
  data PrimaryKey CustomerT f = CustomerId (C f (SqlSerial Int32))
    deriving (Generic, Beamable)
  primaryKey = CustomerId . customerId
-- end

-- snippet:note-table
-- dbo.notes, made by a migration below. customer is the key of a customer.
data NoteT f = Note
  { noteId       :: C f Int32
  , noteCustomer :: PrimaryKey CustomerT f
  , noteBody     :: C f Text
  } deriving (Generic, Beamable)

instance Table NoteT where
  data PrimaryKey NoteT f = NoteId (C f Int32) deriving (Generic, Beamable)
  primaryKey = NoteId . noteId
-- end

-- snippet:database
-- The database: its tables, and the names of the tables and columns
-- (by default customerName is the column "customer_name").
data ExampleDb f = ExampleDb
  { customers :: f (TableEntity CustomerT)
  , notes     :: f (TableEntity NoteT)
  } deriving (Generic, Database be)

exampleDb :: DatabaseSettings be ExampleDb
exampleDb = defaultDbSettings `withDbModification` dbModification
  { customers = setEntityName "customers" <> modifyTableFields tableModification
      { customerId = "id", customerName = "name", customerEmail = "email"
      , customerCreatedAt = "created_at" }
  , notes = setEntityName "notes" <> modifyTableFields tableModification
      { noteId = "id", noteCustomer = CustomerId "customer_id", noteBody = "body" }
  }
-- end

-- snippet:connect
-- runBeamMSSQL runs beam statements on a connection of mssql-simple.
countCustomers :: Connection -> IO (Maybe Int32)
countCustomers conn =
  runBeamMSSQL conn $ runSelectReturningOne $ select $
    aggregate_ (\_ -> as_ @Int32 countAll_) (all_ (customers exampleDb))
-- end

-- snippet:insert
-- default_ leaves a column to its default (the IDENTITY, created_at);
-- runInsertReturningList returns the rows inserted (OUTPUT INSERTED.*).
addCustomers :: MSSQLM [Customer]
addCustomers =
  runInsertReturningList $ insert (customers exampleDb) $ insertExpressions
    [ Customer default_ (val_ "Alice") (val_ (Just "alice@example.com")) default_
    , Customer default_ (val_ "Bob") (val_ Nothing) default_ ]
-- end

-- snippet:select
-- filter_, orderBy_ and limit_ (TOP, or OFFSET ... FETCH).
withEmail :: MSSQLM [Customer]
withEmail = runSelectReturningList $ select $
  limit_ 10 $ orderBy_ (asc_ . customerName) $
    filter_ (\c -> isJust_ (customerEmail c)) (all_ (customers exampleDb))
-- end

-- snippet:lookup
findCustomer :: Int32 -> MSSQLM (Maybe Customer)
findCustomer i = runSelectReturningOne $
  lookup_ (customers exampleDb) (CustomerId (SqlSerial i))
-- end

-- snippet:update
changeEmail :: Int32 -> Maybe Text -> MSSQLM ()
changeEmail i email = runUpdate $
  update (customers exampleDb)
         (\c -> customerEmail c <-. val_ email)
         (\c -> customerId c ==. val_ (SqlSerial i))
-- end

-- snippet:delete
removeCustomer :: Int32 -> MSSQLM ()
removeCustomer i = runDelete $
  delete (customers exampleDb) (\c -> customerId c ==. val_ (SqlSerial i))
-- end

-- snippet:upsert
-- insertOnConflict is a MERGE statement: a new note, or a new body for an
-- existing id.
saveNote :: Int32 -> Int32 -> Text -> MSSQLM ()
saveNote i customer body = runInsert $
  insertOnConflict (notes exampleDb)
    (insertValues [Note i (CustomerId (SqlSerial customer)) body])
    (conflictingFields primaryKey)
    (onConflictUpdateSet (\n new -> noteBody n <-. noteBody new))
-- end

-- snippet:join
-- A left join and an aggregate: each customer with the number of notes.
noteCounts :: MSSQLM [(Text, Int32)]
noteCounts = runSelectReturningList $ select $
  orderBy_ (asc_ . fst) $
  aggregate_ (\(c, n) -> (group_ (customerName c), as_ @Int32 (count_ (noteId n)))) $ do
    c <- all_ (customers exampleDb)
    n <- leftJoin_ (all_ (notes exampleDb)) (\n -> noteCustomer n ==. primaryKey c)
    pure (c, n)
-- end

-- snippet:migration
-- A migration that creates dbo.notes; executeMigration runs its statements.
createNotes :: Migration MSSQL (CheckedDatabaseEntity MSSQL db (TableEntity NoteT))
createNotes = createTable "notes" $ Note
  (field "id" int notNull)
  (CustomerId (field "customer_id" int notNull))
  (field "body" nvarcharMax notNull)
-- end

main :: IO ()
main = do
  s <- fromEnvironment settings
  prepareDatabase s
  conn <- connectWith s
  n0 <- countCustomers conn
  check "empty" (Just 0) n0

  -- snippet:run
  [alice, bob] <- runBeamMSSQL conn addCustomers
  runBeamMSSQL conn $ changeEmail (unSerial (customerId bob)) (Just "bob@example.com")
  -- end
  check "keys" (1, 2) (unSerial (customerId alice), unSerial (customerId bob))
  Just a <- runBeamMSSQL conn (findCustomer 1)
  check "found" ("Alice", Just "alice@example.com") (customerName a, customerEmail a)
  es <- runBeamMSSQL conn withEmail
  check "select" ["Alice", "Bob"] (map customerName es)

  -- snippet:transaction
  -- withTransaction of mssql-simple: the exception rolls back the insert.
  r <- try $ withTransaction conn $ runBeamMSSQL conn $ do
    _ <- addCustomers
    liftIO (ioError (userError "abort"))
  -- end
  check "rolled back" True (either (const True) (const False) (r :: Either SomeException ()))
  n1 <- countCustomers conn
  check "rows" (Just 2) n1

  -- snippet:run-migration
  _ <- runBeamMSSQL conn (executeMigration runNoReturn createNotes)
  -- end
  runBeamMSSQL conn $ do
    saveNote 1 2 "first note"
    saveNote 1 2 "first note, edited"
    saveNote 2 2 "second note"
  cs <- runBeamMSSQL conn noteCounts
  check "join" [("Alice", 0), ("Bob", 2)] cs

  -- snippet:debug
  -- runBeamMSSQLDebug prints each statement with its values.
  _ <- runBeamMSSQLDebug putStrLn conn (findCustomer 2)
  -- end
  runBeamMSSQL conn (removeCustomer 1)
  gone <- runBeamMSSQL conn (findCustomer 1)
  check "deleted" Nothing (fmap customerName gone)
  close conn
  putStrLn "beam-example: OK"
