---
title: beam-mssql
nav_order: 6
---

# beam-mssql
{: .no_toc }

A backend for [beam](https://haskell-beam.github.io/beam/): queries written
as typed Haskell expressions (joins, aggregates, window functions, CTEs),
inserts with `RETURNING`, upserts, and migrations with beam-migrate.
[Hackage](https://hackage.haskell.org/package/beam-mssql) ·
[API reference](https://hackage.haskell.org/package/beam-mssql/docs/Database-Beam-MSSQL.html) ·
[Example program](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/beam/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

The examples use the [example database](getting-started#the-example-database).
The packages are `beam-core`, `beam-mssql` and `mssql-simple` (for the
connection):

{% include snippets/beam/imports.md %}

The tables need these extensions: `DeriveAnyClass`, `DeriveGeneric`,
`FlexibleContexts`, `FlexibleInstances`, `OverloadedStrings`,
`StandaloneDeriving`, `TypeFamilies`, `TypeApplications`.

## Tables and the database

A table is a record whose fields are columns, with a type parameter `f`.
This one maps the existing table `dbo.customers`:

{% include snippets/beam/table.md %}

`SqlSerial` marks an `IDENTITY` column. A table can hold the key of another
table (a foreign key); `dbo.notes` is made by a
[migration](#migration) below:

{% include snippets/beam/note-table.md %}

The database lists the tables. `defaultDbSettings` names a table and its
columns after the fields; `withDbModification` gives other names:

{% include snippets/beam/database.md %}

## Connecting

The connection is the one of mssql-simple; see
[its settings](mssql-simple#connecting):

{% include snippets/beam/settings.md %}

`runBeamMSSQL conn` runs an action of the monad `MSSQLM` (the beam statements)
on a connection:

{% include snippets/beam/connect.md %}

## Reading data

`all_` is all the rows of a table; `filter_`, `orderBy_`, `limit_` and
`offset_` become `WHERE`, `ORDER BY`, `TOP` and `OFFSET ... FETCH`:

{% include snippets/beam/select.md %}

`lookup_` finds a row by its primary key:

{% include snippets/beam/lookup.md %}

A query is a monad: each `all_` or join adds a table. `leftJoin_` gives the
columns of the right table as `Maybe`, and `aggregate_` groups the rows:

{% include snippets/beam/join.md %}

`runSelectReturningList` reads all rows; `runSelectReturningOne` expects at
most one. Window functions (`over_`, `rank_`), `union_`, `except_`,
`intersect_`, subqueries, `exists_` and common table expressions (`selecting`,
`reusing`) are supported too.

## Inserting, updating and deleting

`insertExpressions` inserts rows; `default_` leaves a column to the database
(the `IDENTITY` value, a `DEFAULT`). `runInsertReturningList` returns the rows
inserted, by `OUTPUT INSERTED.*`:

{% include snippets/beam/insert.md %}

{% include snippets/beam/update.md %}

{% include snippets/beam/delete.md %}

These are actions of `MSSQLM`; run them with `runBeamMSSQL`:

{% include snippets/beam/run.md %}

`insertOnConflict` (from `Database.Beam.Backend.SQL.BeamExtensions`) is one
`MERGE` statement:

{% include snippets/beam/upsert.md %}

`runUpdateReturningList` and `runDeleteReturningList` return the rows changed
(`OUTPUT INSERTED.*` / `OUTPUT DELETED.*`). A large insert is sent in chunks,
as SQL Server takes at most 2100 parameters in a statement.

## Transactions

`runBeamMSSQL` does not start a transaction: each statement is committed by
itself. Put the actions in `withTransaction` of mssql-simple to make them one
transaction:

{% include snippets/beam/transaction.md %}

## Migration

beam-migrate makes the tables from the Haskell definitions:

{% include snippets/beam/imports-migrate.md %}

{% include snippets/beam/migration.md %}

{% include snippets/beam/run-migration.md %}

The column types are those of beam-migrate (`int`, `varchar`, `timestamp`,
...) and of `Database.Beam.MSSQL.Migrate` (`nvarcharMax`, `datetime2`,
`uniqueidentifier`, ...). `Database.Beam.MSSQL.Migrate` also has:

- `migrationBackend`, for the `beam-migrate` command line tool;
- `getDbConstraints`, which reads the tables, columns, keys, indexes and
  foreign keys of the database, so that `autoMigrate` and
  `verifySchema` can compare them with the Haskell definitions;
- `migrateScript`, the migration as a T-SQL script with `GO`.

{: .note }
`autoMigrate` makes the whole database match the definitions (and refuses to
drop data): give the application a database of its own. `NVARCHAR(MAX)`, the
type of `Text`, cannot be a key of an index: give indexed text columns a
length (`varchar (Just 100)`).

## Seeing the SQL

`runBeamMSSQLDebug` prints each statement with its parameters:

{% include snippets/beam/debug.md %}

```
SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[email] AS [res2], [t0].[created_at] AS [res3] FROM [customers] AS [t0] WHERE ([t0].[id]) = (@p1)
-- With values: [("@p1",ParamValue TIIntN4 (Just "\STX\NUL\NUL\NUL"))]
```

The values are sent as parameters (`@p1`, ...), not in the SQL text.

## Types

| Haskell | SQL Server (the type beam-migrate makes) |
|---|---|
| `Int16`, `Int32`, `Int64` | `SMALLINT`, `INT`, `BIGINT` |
| `SqlSerial Int32`, `SqlSerial Int64` | `INT IDENTITY(1,1)`, `BIGINT IDENTITY(1,1)` |
| `Word8` | `TINYINT` |
| `Double`, `Float` | `FLOAT`, `REAL` |
| `Scientific` | `NUMERIC(20, 10)` (any `decimal` / `numeric` can be read) |
| `Bool` | `BIT` |
| `Text` | `NVARCHAR(MAX)` |
| `ByteString` | `VARBINARY(MAX)` |
| `Day`, `TimeOfDay` | `DATE`, `TIME(7)` |
| `LocalTime`, `UTCTime` | `DATETIME2(7)` |
| `ZonedTime` | `DATETIMEOFFSET(7)` |
| `UUID` | `UNIQUEIDENTIFIER` |

## How beam's SQL is written

T-SQL differs from the SQL of beam in places:

- `limit_` is `TOP (n)`, or `OFFSET ... FETCH` with `orderBy_`;
  `nullsFirst_` / `nullsLast_` add a `CASE WHEN x IS NULL` key.
- A condition used as a value is `CASE WHEN ... THEN 1 ELSE 0 END`, as T-SQL
  has no Boolean values; `charLength_` is `LEN`, which ignores trailing
  spaces.
- `insertOnConflict` is `MERGE ... WITH (HOLDLOCK)` and needs the columns of
  the conflict (`anyConflict` is not supported).
- `filterWhere_`, `nthValue_`, the regression aggregates, `similarTo_`,
  `intersectAll_` / `exceptAll_` and arrays are not supported.
- `position_` (beam-core 0.11.1) and `outerJoin_` of two subqueries are wrong
  in beam itself, for all backends.

## More

- [The README](https://github.com/mitsuji/beam-mssql#readme): the SQL that
  each construct becomes, the types, beam-migrate and the limits
- [beam's user guide](https://haskell-beam.github.io/beam/)
