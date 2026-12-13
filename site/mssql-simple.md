---
title: mssql-simple
nav_order: 3
---

# mssql-simple
{: .no_toc }

SQL with named parameters, rows converted to tuples and records, stored
procedures, table-valued parameters and streaming.
[Hackage](https://hackage.haskell.org/package/mssql-simple) ·
[API reference](https://hackage.haskell.org/package/mssql-simple/docs/Database-MSSQLServer-Query.html) ·
[Example program](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/simple/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

The examples use the [example database](getting-started#the-example-database)
and need `OverloadedStrings` (and `DeriveGeneric`, `DeriveAnyClass` for
records). Two modules have everything:

{% include snippets/simple/imports.md %}

## Connecting

Describe the server with `ConnectSettings`, starting from
`defaultConnectSettings`:

{% include snippets/simple/settings.md %}

`connectWith` opens the connection and `close` closes it; use `bracket` so
that it is closed even when an exception is thrown:

{% include snippets/simple/connect.md %}

The settings you will use most:

| Field | Default | |
|---|---|---|
| `csHost`, `csPort` | `""`, `1433` | The server. For a named instance, its port |
| `csDatabase` | `""` | The database (`""`: the default database of the login) |
| `csAuthentication` | | `SqlPassword user password`, or an Entra ID token (`AccessToken`, see [Microsoft Entra ID](entra)) |
| `csEncrypt` | `EncryptMandatory` | The whole session is encrypted with TLS 1.2. `EncryptStrict` for TDS 8.0 (TLS first, TLS 1.3 possible; SQL Server 2022, Azure SQL) |
| `csTrustServerCertificate` | `False` | `True` skips the validation of the server certificate. For development servers with a self-signed certificate only |
| `csCAFile` | `Nothing` | A PEM file of additional trusted CA certificates (a private CA) |
| `csHostNameInCertificate` | `Nothing` | The name expected in the certificate, when `csHost` is an IP address or an alias |
| `csConnectTimeout` | `Just 15` | Seconds for the login |
| `csCommandTimeout` | `Nothing` | Seconds for each request; on a timeout the request is cancelled and `ResponseTimeout` is thrown |
| `csApplicationName` | `""` | Shown in `sys.dm_exec_sessions` |
| `csConnectRetryCount` | `2` | Retries of the login on transient errors (Azure SQL failover, throttling) |

{: .important }
In production, keep `csTrustServerCertificate = False`. The certificate is
validated against the system's trusted CAs and `csHost`. If the server uses a
certificate of a private CA, give that CA in `csCAFile`.

A `Connection` can be used from several threads (requests are serialized).
A web application usually keeps a pool of connections, for example with
[resource-pool](https://hackage.haskell.org/package/resource-pool); see
[Sharing connections](https://github.com/mitsuji/mssql-simple#sharing-connections).

## Reading data

`query` runs a statement with parameters and converts each row. A row can be
converted to a tuple, `Only a` (one column) or a record that derives
`FromRow`:

{% include snippets/simple/record.md %}

Parameters are written `@name` in the SQL and given as `"@name" =: value`.
They are sent separately from the SQL (with `sp_executesql`), so there is no
SQL injection and the server can reuse the plan.

{% include snippets/simple/select-one.md %}

{% include snippets/simple/select.md %}

Column types and Haskell types:

| SQL Server | Haskell |
|---|---|
| `int`, `bigint`, `smallint`, `tinyint` | `Int`, `Int64`, `Int32`, `Int16`, `Word8`, `Integer` |
| `bit` | `Bool` |
| `decimal(p,s)`, `numeric(p,s)` | `Fixed` (e.g. `Fixed E2` for two decimal places) |
| `money`, `smallmoney` | `Money` |
| `float`, `real` | `Double`, `Float` |
| `nvarchar`, `nchar`, `ntext`, `varchar`, `char`, `text` | `Text`, lazy `Text`, `String` (`varchar` is decoded in the code page of its collation) |
| `varbinary`, `binary`, `image` | `ByteString` (strict or lazy) |
| `date`, `time` | `Day`, `TimeOfDay` |
| `datetime2`, `datetime`, `smalldatetime` | `LocalTime`, `UTCTime` |
| `datetimeoffset` | `ZonedTime`, `UTCTime` |
| `uniqueidentifier` | `UUID` |
| a nullable column | `Maybe a` |

Reading `NULL` into a type that is not `Maybe` throws `ConversionError`
(with the column and the types).

### Columns by name

Records match the columns by position by default. With
`genericFromRowByName`, the fields match the columns of their names, in any
order (case-insensitive):

{% include snippets/simple/by-name.md %}

In a hand-written `FromRow` instance, `fieldNamed "email"` reads one column
by name and `field` reads the next column by position; they can be mixed.

### Large results

`query` reads the whole result into memory. `fold` processes the rows as they
arrive:

{% include snippets/simple/fold.md %}

## Inserting, updating and deleting

`execute` runs a statement and returns the number of rows affected. To get
the value of an `IDENTITY` column, use `OUTPUT INSERTED.id` with `query`:

{% include snippets/simple/insert.md %}

{% include snippets/simple/update.md %}

{% include snippets/simple/delete.md %}

`query_` and `execute_` are the versions without parameters.

## Transactions

{% include snippets/simple/transaction.md %}

`withTransactionLevel Serializable conn action` runs the transaction at an
isolation level (`ReadCommitted`, `RepeatableRead`, `Snapshot` ...).
Without a transaction, every statement is committed on its own.

## Stored procedures

These procedures are made by
[procedures.sql](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/simple/procedures.sql),
which the example program runs:

{% include snippets/simple/procedures-sql.md %}

### Output parameters and the return status

{% include snippets/simple/proc-output.md %}

A parameter with a default (`@email` here) can be left out. `outputValue`
throws `ConversionError` when there is no such output parameter or its value
does not convert to the type.

### Result sets

{% include snippets/simple/proc-results.md %}

The result sets that the function does not read are skipped (`callProc_`
reads none). The output parameters are the second element of the result of
`callProc`.

### Table-valued parameters

{% include snippets/simple/proc-tvp.md %}

`tvp` can also be a parameter of a statement (`query conn "SELECT ... JOIN
@ids ..." ["@ids" =: tvp "dbo.id_list" rows]`). The rows can be records with
`deriving (Generic, ToRow)`; their fields are the columns of the type, in
order.

## Bulk load

`bulkInsert` loads many rows in one request with the bulk load protocol
(`INSERT BULK`, as `bcp` and `SqlBulkCopy` do): much faster than INSERT
statements for thousands of rows.

{% include snippets/simple/bulk.md %}

- The rows are tuples, `Only`, or records with `deriving (Generic, ToRow)`,
  as for `tvp`. Their fields fill the named columns, in order. The other
  columns get their default (an `IDENTITY` column its next value).
- The server wants the values in the exact types of the columns, so the
  types are read from the table first and the values are converted: an
  `Int` to `tinyint` ... `bigint`, `decimal` or `float`, a `Text` to
  `nvarchar`, or to `varchar` in the code page of the column, a `LocalTime`
  to `datetime2` or `datetime`, and so on. A value that does not fit (out of
  range, too long, a character the code page does not have, NULL for a NOT
  NULL column) is a `BulkError`, and nothing is sent.
- As with `bcp`, CHECK and FOREIGN KEY constraints are not checked and
  triggers are not run, unless the options say so:

```haskell
bulkInsertWith defaultBulkOptions { bulkCheckConstraints = True, bulkFireTriggers = True, bulkTabLock = True }
  conn "dbo.customers" ["name", "email"] rows
```

- A call is one statement: it is rolled back as a whole when it fails, and
  it is part of the transaction of `withTransaction`. The rows are encoded
  before they are sent, so load a very large data set in batches (e.g. of
  10,000 rows).

## Errors

{% include snippets/simple/errors.md %}

`SqlError` has the number, the severity, the message, the procedure and the
line of the error (`sqlErrorAll` has every error of the request). A query
that is interrupted by `csCommandTimeout`, `System.Timeout.timeout` or another
asynchronous exception is cancelled on the server, and the connection can
still be used.

## More

- Several result sets of a statement: `queryMultiple`, `nextResult`
- Output parameters of a statement: `executeWithOutputs`
- Pools, timeouts, messages, retries, certificates: [Advanced topics](advanced)
- Messages of `PRINT`: `setMessageHandler`

See the [README](https://github.com/mitsuji/mssql-simple#queries) and the
[API reference](https://hackage.haskell.org/package/mssql-simple/docs/Database-MSSQLServer-Query.html).
