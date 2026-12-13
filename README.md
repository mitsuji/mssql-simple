# mssql-simple: SQL Server client library implemented in Haskell

This is a Haskell implementation of client library for Microsoft SQL Server.


## Documentation

**[Haskell for SQL Server](https://mitsuji.github.io/mssql-simple/)**
([日本語](https://mitsuji.github.io/mssql-simple/ja/)): guides of
mssql-simple, HDBC-mssql (with HRR) and persistent-mssql, the same
operations with each side by side, Microsoft Entra ID (Azure SQL without a
password), advanced topics and a sample application. The code of the site is
built and run against SQL Server by CI ([site/examples](site/examples)).

More examples:

* [mssql-simple-example](https://github.com/mitsuji/mssql-simple-example):
  the query API (`query/Main.hs`), the original `sql` / `rpc` API
  (`app/Main.hs`), Azure SQL with a managed identity and a connection pool
  (`azure/Main.hs`)
* [haskell-mssql-wp-like](https://github.com/mitsuji/haskell-mssql-wp-like):
  a web application whose database access is written with mssql-simple,
  HDBC-mssql, HRR and persistent-mssql


## Connecting

`connectWith` is the recommended way to connect (since 0.7). The whole session
is encrypted (TLS 1.2, or TLS 1.3 with TDS 8.0 strict mode), the server
certificate is validated and TDS 7.4 is used.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Control.Exception (bracket)
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

main :: IO ()
main = do
  let settings = defaultConnectSettings { csHost = "localhost"
                                        , csDatabase = "master"
                                        , csAuthentication = SqlPassword "sa" "password"
                                        -- a development server with a self-signed certificate:
                                        , csTrustServerCertificate = True
                                        }
  bracket (connectWith settings) close $ \conn -> do
    [Only n] <- query_ conn "SELECT 2 + 2" :: IO [Only Int]
    print n
```

`connect` / `ConnectInfo` still work as before (TDS 7.1, only the login packet
is encrypted, the certificate is not validated) and are kept for compatibility.

### Azure SQL Database with a managed identity

The `mssql-simple-entra` package (in this repository) gets Microsoft Entra ID
access tokens: managed identity (Azure Container Apps, App Service,
Functions, VMs, AKS), workload identity, service principal, Azure CLI.

```haskell
import Database.MSSQLServer.Entra

main = do
  auth <- entraAuthentication defaultCredential  -- tokens are cached and refreshed
  let settings = defaultConnectSettings { csHost = "myserver.database.windows.net"
                                        , csDatabase = "mydb"
                                        , csAuthentication = auth
                                        }
  ...
```

On Container Apps, enable a managed identity for the app, create a database
user for it (`CREATE USER [my-app] FROM EXTERNAL PROVIDER;` plus roles) and set
`AZURE_CLIENT_ID` when the identity is user-assigned. Both the Proxy and the
Redirect connection policies are supported.

## Queries

```haskell
{-# LANGUAGE OverloadedStrings, DeriveGeneric, DeriveAnyClass #-}
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

data Customer = Customer { customerId :: Int, customerName :: Text, email :: Maybe Text }
  deriving (Show, Generic, FromRow)

findCustomers :: Connection -> Text -> IO [Customer]
findCustomers conn prefix =
  query conn "SELECT id, name, email FROM customers WHERE name LIKE @p + '%'" ["@p" =: prefix]

rename :: Connection -> Int -> Text -> IO Int64   -- rows affected
rename conn i name =
  execute conn "UPDATE customers SET name = @name WHERE id = @id" ["@id" =: i, "@name" =: name]
```

* Parameters (`"@name" =: value`) are sent with `sp_executesql`; their SQL
  types come from the Haskell types (`Int` is `bigint`, `Text` is
  `nvarchar(4000)` or `nvarchar(max)`, `Day` is `date`, `UTCTime` is
  `datetime2`, `Maybe a` is a nullable `a` ...).
* Rows convert to tuples, `Only a`, or records with `deriving (Generic, FromRow)`
  (columns are matched by position), or by name with `fieldNamed` /
  `fromRow = genericFromRowByName`.
* `nvarchar` and also `varchar` / `char` / `text` columns read as `Text` or
  `String`; the non-Unicode ones are decoded in the code page of their
  collation.
* `query_` / `execute_` take no parameters; `fold` processes rows as they
  arrive; `queryMultiple` reads several result sets of different types.
* Errors are thrown as `SqlError` (number, severity, message ... of every
  error), conversion failures as `ConversionError`; INFO messages
  (`PRINT`) go to `setMessageHandler` / `csOnMessage`.
* `withTransactionLevel Serializable conn action`.

### Stored procedures, output parameters, table-valued parameters

```haskell
-- CREATE PROCEDURE dbo.AddCustomer @name nvarchar(50), @id int OUTPUT AS ...
out <- callProc_ conn "dbo.AddCustomer" ["@name" =: name, output "@id" (0 :: Int32)]
newId <- outputValue out "@id" :: IO Int32
print (returnStatus out)          -- RETURN n

-- result sets of a procedure: callProc conn name params (\results -> nextResult results)

-- CREATE TYPE dbo.IdList AS TABLE (id int)
cs <- query conn "SELECT c.* FROM customers c JOIN @ids i ON c.id = i.id"
        ["@ids" =: tvp "dbo.IdList" (map Only ids)] :: IO [Customer]
```

* `callProc` calls a procedure by name (an RPC); its result sets are read
  like those of `queryMultiple`, and the output parameters and the return
  status come back as `Outputs`. `executeWithOutputs` reads the output
  parameters of a statement (`SELECT @n = COUNT(*) ...`).
* `tvp` takes tuples, `Only`, or records with `deriving (Generic, ToRow)`.
  The type name can be empty when calling a procedure.

### Bulk load

```haskell
-- CREATE TABLE dbo.events (id int IDENTITY PRIMARY KEY, kind varchar(20), at datetime2, amount decimal(10,2))
n <- bulkInsert conn "dbo.events" ["kind", "at", "amount"]
       [ (kind, at, amount) | ... ] :: IO Int64   -- e.g. (Text, LocalTime, Double) rows

n' <- bulkInsertWith defaultBulkOptions { bulkTabLock = True, bulkCheckConstraints = True }
        conn "dbo.events" ["kind", "at", "amount"] rows
```

* The bulk load protocol (`INSERT BULK`, as `bcp` and `SqlBulkCopy`): much
  faster than INSERT statements for many rows. Rows are `ToRow` values, as
  for `tvp`.
* The values are converted to the types of the columns, read from the table
  (an integer to any integer / decimal / float column, `Text` to `nvarchar`
  or to `varchar` in the code page of the column, ...). A value that does not
  fit is a `BulkError`, and nothing is sent.
* As with `bcp`, constraints are not checked and triggers are not run unless
  `bulkCheckConstraints` / `bulkFireTriggers` are set.

The original `sql` / `rpc` functions are unchanged.

### Sharing connections

A `Connection` can be used from several threads (requests are serialized).
For a web application, use a pool, e.g. with
[resource-pool](https://hackage.haskell.org/package/resource-pool):

```haskell
import Control.Exception (mask, onException)
import Data.Pool

newConnectionPool :: ConnectSettings -> IO (Pool Connection)
newConnectionPool settings =
  newPool $ defaultPoolConfig (connectWith settings) close 300 10

-- Drop the connection only when it is broken.
withConnection :: Pool Connection -> (Connection -> IO a) -> IO a
withConnection pool act = mask $ \restore -> do
  (conn, local) <- takeResource pool
  let release = do
        broken <- isBroken conn
        if broken then destroyResource pool local conn else putResource local conn
  r <- restore (act conn) `onException` release
  release
  return r
```

### Large results

`query`, `sql` and `rpc` read the whole result before returning it. `fold`
(and `foldSql` / `foldRpc` for the original API) process the rows as they
arrive, with at most a few packets in memory:

```haskell
n <- fold conn "SELECT id, name FROM customers WHERE active = @a" ["@a" =: True] 0 $
  \acc (i, name) -> do
    T.hPutStrLn h (T.pack (show (i :: Int)) <> "," <> name)
    return (acc + 1 :: Int)
```

Throwing from the folding function stops the query (it is cancelled, see
below).

### Timeouts and cancellation

A request that is interrupted, by the command timeout (`csCommandTimeout`,
which throws `ResponseTimeout`) or by an asynchronous exception
(`System.Timeout.timeout`, `killThread`, `Control.Concurrent.Async.cancel`,
the request timeout of a web server ...), is cancelled on the server with an
ATTENTION, and the connection stays usable: the rest of the response is
discarded in the background and the next request on the connection waits for
that. Only when the server does not acknowledge the cancellation within 10
seconds (or on an I/O or protocol error) is the connection closed and marked
broken (`isBroken`).

```haskell
r <- timeout 5000000 $ query_ conn "SELECT ..."   -- gives up after 5 seconds
```

A cancelled statement is not rolled back automatically: inside an explicit
transaction, roll back (`withTransaction` does) or use `SET XACT_ABORT ON`.

`connectWith` retries transient errors (Azure SQL failover and throttling,
network errors) `csConnectRetryCount` times; `isTransientError` can be used to
retry your own operations.

### Supported servers

SQL Server 2008 or later (TDS 7.3 / 7.4), Azure SQL Database, Azure SQL
Managed Instance. Tested with SQL Server 2017, 2019, 2022.

GHC 9.2 - 9.12.

### Tests

```
cabal test mssql-simple-test mssql-simple-entra-test
MSSQL_HOST=localhost MSSQL_PASSWORD=... cabal test mssql-simple-integration
```

The integration tests need a SQL Server, e.g.
`docker run -e ACCEPT_EULA=Y -e MSSQL_SA_PASSWORD=... -p 1433:1433 mcr.microsoft.com/mssql/server:2022-latest`.
`scripts/mssql-test-cert.sh` installs a certificate from a throw-away CA into
the container; set `MSSQL_CA_FILE` to the CA to run the certificate validation
tests too.


## Related projects

* [mssql-simple-example](https://github.com/mitsuji/mssql-simple-example)
  : Usage example of mssql-simple  
  https://github.com/mitsuji/mssql-simple-example
  
* [ms-tds](https://github.com/mitsuji/ms-tds)
  : TDS Protocol implemented in Haskell  
  https://github.com/mitsuji/ms-tds
  

## Advantage

* ODBC independent

* Implemented only with Haskell (Independent of other languages ​​and environments)

* Supports encryption of the whole session (TLS 1.2 / TDS 8.0) with certificate validation

* Supports Microsoft Entra ID (Azure AD) access tokens

* Supports simultaneous acquisition of multiple record sets

* Supports stored procedure RPC

* Supports Transaction

* TDS 7.4 (connectWith) and TDS 7.1 (connect)



## Todo

* Mars support
* SSPI (Windows / Kerberos) authentication
* Distributed Transaction
