---
title: persistent-mssql
nav_order: 5
---

# persistent-mssql
{: .no_toc }

A backend for [persistent](https://hackage.haskell.org/package/persistent):
entities, typed filters, migrations and connection pools, as used by Yesod
and Servant applications.
[Hackage](https://hackage.haskell.org/package/persistent-mssql) ·
[API reference](https://hackage.haskell.org/package/persistent-mssql/docs/Database-Persist-MSSQL.html) ·
[Example program](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/persistent/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

The examples use the [example database](getting-started#the-example-database).
The packages are `persistent`, `persistent-mssql` and `monad-logger`:

{% include snippets/persistent/imports.md %}

The entity definitions need these extensions: `DataKinds`,
`DerivingStrategies`, `FlexibleInstances`, `GADTs`,
`GeneralizedNewtypeDeriving`, `MultiParamTypeClasses`, `OverloadedStrings`,
`QuasiQuotes`, `StandaloneDeriving`, `TemplateHaskell`, `TypeFamilies`,
`TypeOperators`, `UndecidableInstances`.

## Entities

An entity is a table. This one maps the existing table `dbo.customers`:

{% include snippets/persistent/entity.md %}

It makes the record `Customer`, the key type `CustomerId` (the `id` column)
and the field names for filters and updates (`CustomerName`,
`CustomerEmail`).

## Connecting

`ConnectSettings` is the one of mssql-simple, re-exported by
`Database.Persist.MSSQL`; see [its fields](mssql-simple#connecting).

{% include snippets/persistent/settings.md %}

`withMSSQLPool settings size` opens a pool of connections; `runSqlPool` runs
an action of persistent on one of them:

{% include snippets/persistent/connect.md %}

`withMSSQLPool` runs in a monad with a logger (`MonadLoggerIO`): use
`runNoLoggingT`, or `runStdoutLoggingT` to see the SQL. `withMSSQLConn`
opens a single connection (`runSqlConn`). In a web application, create the
pool once with `createMSSQLPool` and keep it.

## Reading data

{% include snippets/persistent/select-one.md %}

{% include snippets/persistent/select.md %}

`selectList` returns `Entity Customer` values: `entityKey` is the key and
`entityVal` the record. `selectFirst`, `count`, `exists` and `selectSource`
(the rows as a stream) take the same filters.

## Inserting, updating and deleting

`insert` returns the key that the database made (the `IDENTITY` value):

{% include snippets/persistent/insert.md %}

{% include snippets/persistent/update.md %}

{% include snippets/persistent/update-where.md %}

{% include snippets/persistent/delete.md %}

These are actions of `SqlPersistT`; run them with `runSqlPool`:

{% include snippets/persistent/run.md %}

`fromSqlKey` converts a key to an `Int64`, `toSqlKey` back.

`upsert`, `putMany` and `repsertMany` are one `MERGE` statement of SQL
Server.

## Transactions

Each `runSqlPool` (or `runSqlConn`) is one transaction: committed when the
action returns, rolled back when it throws:

{% include snippets/persistent/transaction.md %}

`transactionSave` commits in the middle of an action and `transactionUndo`
rolls back. `runSqlPoolWithIsolation` takes an isolation level.

## Raw SQL

For what the filters cannot express (`LIKE`, joins, `OUTPUT`), `rawSql`
reads entities or tuples of `Single a`:

{% include snippets/persistent/raw.md %}

`rawExecute` runs a statement without rows. Parameters are `?` and values of
`PersistValue`.

## Migration

`mkMigrate` makes a migration of the entities, and `runMigration` creates or
changes their tables:

{% include snippets/persistent/migration-entity.md %}

{% include snippets/persistent/migration.md %}

The first run creates the table:

```
Migrating: CREATe TABLE [notes] ([id] BIGINT IDENTITY(1,1) NOT NULL PRIMARY KEY, [customer] BIGINT NOT NULL, [body] NVARCHAR(MAX) NOT NULL)
```

{: .note }
The tables are made in the default schema of the user. A key is `BIGINT
IDENTITY(1,1)`, `Text` is `NVARCHAR(MAX)` (`maxlen=n` for `NVARCHAR(n)`),
`UTCTime` is `DATETIME2(7)` in UTC. An entity can map an existing table
without migration, as `Customer` above.

## Errors

{% include snippets/persistent/errors.md %}

`SqlError` (from `Database.MSSQLServer.Query` of mssql-simple) has the
number, the message and the other details of the error.

## More

- [The README](https://github.com/mitsuji/persistent-mssql#readme): the
  details of the types, upsert, streaming and migration
- [persistent's documentation](https://www.yesodweb.com/book/persistent)
