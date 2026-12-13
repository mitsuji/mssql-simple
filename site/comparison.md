---
title: Side by side
nav_order: 7
---

# Side by side
{: .no_toc }

The same operations on the [example table](getting-started#the-example-database)
with each library. All the code is from the example programs, which CI builds
and runs against SQL Server.
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## Which one?

| | mssql-simple | HDBC-mssql | HRR | persistent-mssql | beam-mssql |
|---|---|---|---|---|---|
| You write | SQL | SQL | Haskell (typed queries) | Haskell (entities, filters) and SQL | Haskell (typed queries) |
| Parameters | `@name` | `?` | placeholders | values | values (`val_`) |
| Rows are | tuples, records (`FromRow`) | `[SqlValue]` | records made by TH | entities | records of the tables |
| Transactions | `withTransaction` | always on; `commit` (or `optAutoCommit`) | as HDBC | one per `runSqlPool` | `withTransaction` of mssql-simple |
| Generated id | `OUTPUT INSERTED.id` | `OUTPUT` or `lastInsertId` | `lastInsertId` | returned by `insert` | `runInsertReturningList` |
| Stored procedures, TVP | [yes](mssql-simple#stored-procedures) | through `withRawConnection` | through HDBC-mssql | `rawSql` with `EXEC` (no TVP) | mssql-simple on the same connection |
| Bulk load | [`bulkInsert`](mssql-simple#bulk-load) | through `withRawConnection` | through HDBC-mssql | through `rawConnection` | mssql-simple on the same connection |
| Migration | | | | yes | yes (beam-migrate) |

All five connect with the same `ConnectSettings` (TLS, Entra ID tokens).

## Connecting

mssql-simple:

{% include snippets/simple/connect.md %}

HDBC-mssql:

{% include snippets/hdbc/connect.md %}

HRR:

{% include snippets/hrr/connect.md %}

persistent-mssql:

{% include snippets/persistent/connect.md %}

beam-mssql:

{% include snippets/beam/connect.md %}

## Getting one row

mssql-simple:

{% include snippets/simple/select-one.md %}

HDBC-mssql (`toCustomer` converts the `SqlValue`s, see the
[guide](hdbc-mssql#reading-data)):

{% include snippets/hdbc/select-one.md %}

HRR:

{% include snippets/hrr/select-one.md %}

persistent-mssql:

{% include snippets/persistent/select-one.md %}

beam-mssql:

{% include snippets/beam/lookup.md %}

## Inserting and getting the id

mssql-simple:

{% include snippets/simple/insert.md %}

HDBC-mssql:

{% include snippets/hdbc/insert.md %}

HRR:

{% include snippets/hrr/insert.md %}

persistent-mssql:

{% include snippets/persistent/insert.md %}

beam-mssql:

{% include snippets/beam/insert.md %}

## Updating

mssql-simple:

{% include snippets/simple/update.md %}

HDBC-mssql:

{% include snippets/hdbc/update.md %}

HRR (with `tsqlUpdate`, see the [guide](hdbc-mssql#inserting-updating-and-deleting-1)):

{% include snippets/hrr/update.md %}

persistent-mssql:

{% include snippets/persistent/update.md %}

beam-mssql:

{% include snippets/beam/update.md %}

## Deleting

mssql-simple:

{% include snippets/simple/delete.md %}

HDBC-mssql:

{% include snippets/hdbc/delete.md %}

HRR:

{% include snippets/hrr/delete.md %}

persistent-mssql:

{% include snippets/persistent/delete.md %}

beam-mssql:

{% include snippets/beam/delete.md %}

## Transactions

mssql-simple:

{% include snippets/simple/transaction.md %}

HDBC-mssql (HRR is the same):

{% include snippets/hdbc/transaction.md %}

persistent-mssql:

{% include snippets/persistent/transaction.md %}

beam-mssql:

{% include snippets/beam/transaction.md %}

## Errors

mssql-simple:

{% include snippets/simple/errors.md %}

HDBC-mssql:

{% include snippets/hdbc/errors.md %}

persistent-mssql:

{% include snippets/persistent/errors.md %}

beam-mssql throws the `SqlError` of mssql-simple, as mssql-simple does.
