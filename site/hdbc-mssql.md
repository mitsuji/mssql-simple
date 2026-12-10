---
title: HDBC-mssql and HRR
nav_order: 4
---

# HDBC-mssql and HRR
{: .no_toc }

A driver for [HDBC](https://hackage.haskell.org/package/HDBC): SQL with `?`
parameters and values as `SqlValue`. On it,
[HRR (relational-record)](https://hackage.haskell.org/package/relational-query-HDBC)
builds typed queries.
[Hackage](https://hackage.haskell.org/package/HDBC-mssql) ·
[API reference](https://hackage.haskell.org/package/HDBC-mssql/docs/Database-HDBC-MSSQL.html) ·
Example programs: [HDBC](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/hdbc/Main.hs),
[HRR](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/hrr/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

The examples use the [example database](getting-started#the-example-database)
and `OverloadedStrings`. The packages are `HDBC` and `HDBC-mssql`:

{% include snippets/hdbc/imports.md %}

## Connecting

`ConnectSettings` is the one of mssql-simple, re-exported by
`Database.HDBC.MSSQL`; see [its fields](mssql-simple#connecting).

{% include snippets/hdbc/settings.md %}

`connectMSSQL` opens the connection and `disconnect` closes it:

{% include snippets/hdbc/connect.md %}

{: .important }
A connection of HDBC-mssql is **not** in autocommit mode: every statement,
also a `SELECT`, runs in a transaction that lasts until `commit` or
`rollback`. A transaction left open holds its locks, so commit after reading
too. `disconnect` rolls back what is not committed.
See [Autocommit](#autocommit) for the other mode.

`connectMSSQLString` takes a connection string of ADO.NET or ODBC instead:

```haskell
conn <- connectMSSQLString
  "Server=tcp:localhost,1433;Database=example;User Id=sa;Password=...;TrustServerCertificate=True"
```

## Reading data

`quickQuery'` runs a statement and returns all the rows as lists of
`SqlValue`. Parameters are `?` in the SQL, given in order with `toSql`;
`fromSql` converts a value to a Haskell type:

{% include snippets/hdbc/record.md %}

{% include snippets/hdbc/select.md %}

{% include snippets/hdbc/select-one.md %}

The values of the columns:

| SQL Server | `SqlValue` | `fromSql` to |
|---|---|---|
| `int`, `smallint`, `tinyint` / `bigint` | `SqlInt32` / `SqlInt64` | `Int`, `Int32`, `Int64`, `Integer` |
| `bit` | `SqlBool` | `Bool` |
| `decimal`, `numeric`, `money` | `SqlRational` | `Rational`, `Double` |
| `float`, `real` | `SqlDouble` | `Double` |
| `nvarchar`, `varchar`, ... | `SqlString` | `Text`, `String` |
| `varbinary`, `binary` | `SqlByteString` | `ByteString` |
| `date`, `time` | `SqlLocalDate`, `SqlLocalTimeOfDay` | `Day`, `TimeOfDay` |
| `datetime2`, `datetime` | `SqlLocalTime` | `LocalTime` |
| `datetimeoffset` | `SqlZonedTime` | `ZonedTime`, `UTCTime` |
| `uniqueidentifier` | `SqlString` | `String` |
| `NULL` | `SqlNull` | `Maybe a` (`Nothing`) |

### Large results

The rows of a statement are read from the server as they are fetched. With a
prepared statement, `fetchRow` takes them one by one:

{% include snippets/hdbc/stream.md %}

`quickQuery` (without `'`) and `fetchAllRows` return the rows lazily.

## Inserting, updating and deleting

`run` executes a statement and returns the number of rows affected. To get
the value of an `IDENTITY` column, add `OUTPUT INSERTED.id` and read it as a
row:

{% include snippets/hdbc/insert.md %}

{% include snippets/hdbc/update.md %}

{% include snippets/hdbc/delete.md %}

Remember to `commit`. When the `INSERT` cannot have an `OUTPUT` clause (one
built by a library), make the connection with `optLastInsertId`:

{% include snippets/hdbc/last-insert-id.md %}

## Transactions

The connection is always in a transaction: `commit` ends it. `withTransaction`
of HDBC commits at the end of an action, or rolls back when it throws:

{% include snippets/hdbc/transaction.md %}

### Autocommit

With `optAutoCommit`, every statement is committed when it ends, and
`inTransaction` runs several in one transaction (`beginTransaction` starts one
that lasts until `commit` or `rollback`):

{% include snippets/hdbc/autocommit.md %}

## Errors

{% include snippets/hdbc/errors.md %}

SQL Server has no SQLSTATE: `seNativeError` is the error number and
`seErrorMsg` the message. A command timeout (`csCommandTimeout`) is a
`SqlError` with `seNativeError` -2; the connection can still be used.

## HRR

[HRR](https://khibino.github.io/haskell-relational-record/) writes queries as
typed Haskell values: the column names and types are checked when the program
is compiled. It runs on HDBC-mssql with
[relational-query-HDBC](https://hackage.haskell.org/package/relational-query-HDBC)
and the SQL Server configuration of
[relational-schemas](https://hackage.haskell.org/package/relational-schemas):

```
build-depends: HDBC, HDBC-mssql, relational-query, relational-query-HDBC, relational-schemas
```

{% include snippets/hrr/imports.md %}

### The table

`defineTableDefault` makes a record type and the column selectors of a
table. Put it in a module of its own (Template Haskell):

{% include snippets/hrr/table.md %}

{: .note }
`defineTableFromDB` reads the columns from the database when the program is
compiled; it works with HDBC-mssql too, but then the build needs the server.

### Connecting

The same connection as HDBC. HRR's `INSERT` has no `OUTPUT` clause, so turn on
`optLastInsertId` to get the generated ids:

{% include snippets/hrr/connect.md %}

### Reading data

A `Relation p r` is a query with a parameter `p` (a placeholder) and rows of
`r`; `runQuery'` runs it:

{% include snippets/hrr/select-one.md %}

{% include snippets/hrr/select.md %}

`><` makes a pair of columns, to select only some:

{% include snippets/hrr/project.md %}

### Inserting, updating and deleting

`insert` with the columns to give (here `name` and `email`; the table makes
`id` and `created_at`):

{% include snippets/hrr/insert.md %}

{: .important }
HRR writes `UPDATE dbo.customers T0 SET ...` and `DELETE FROM dbo.customers
T0 ...`, which SQL Server rejects (an alias of the target table must be
declared in `FROM`). Rewrite them with these two functions until HRR does so:

{% include snippets/hrr/tsql.md %}

{% include snippets/hrr/update.md %}

{% include snippets/hrr/delete.md %}

`runInsert`, `runUpdate` and `runDelete` run them and return the number of
rows; commit as with HDBC:

{% include snippets/hrr/run.md %}

`runKeyUpdate conn (primaryUpdate tableOfCustomers) customer` updates a whole
row by its primary key (this form is accepted as it is).

{: .note }
Other things to know with SQL Server: string literals in queries (`value
"..."`) are not `N'...'`, so pass non-ASCII text as placeholders; HRR has no
lock hints (`UPDLOCK`).

## More

- Stored procedures with output parameters and table-valued parameters:
  `withRawConnection` gives the mssql-simple connection of the same session
- `getTables`, `describeTable`
- [The README](https://github.com/mitsuji/HDBC-mssql#readme) has the details
  of the behaviour (streaming, `varchar` code pages, `SqlNull`)
