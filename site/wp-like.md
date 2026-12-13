---
title: Sample app (wp-like)
nav_order: 10
---

# Sample app: wp-like
{: .no_toc }

A small WordPress-like blog, with a public site and an admin panel, written
with Haskell and SQL Server. Its database access is written **five times**,
with mssql-simple, HDBC-mssql, HRR, persistent-mssql and beam-mssql: you choose one when
you start the server, and the application behaves the same with each.
[GitHub: mitsuji/haskell-mssql-wp-like](https://github.com/mitsuji/haskell-mssql-wp-like)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## What it shows

The guides on this site show each operation on one table. wp-like shows the
libraries in a real application:

- users, sessions, posts, categories and the many-to-many link of posts and
  categories, with paging, filters and counts;
- a connection pool shared by the requests of a web server
  ([Scotty](https://hackage.haskell.org/package/scotty));
- one transaction per request, and business errors turned into HTTP statuses;
- logins with least privilege: the web login can only run stored procedures
  and read; the tables are written only through procedures, or by a separate
  login for the backends that write tables directly;
- tests that check that the five backends give the same answers.

## The five backends

| Backend | Reads | Writes |
|---|---|---|
| [mssql-simple](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/mssql-simple/src/WpLike/Backend) | stored procedures (`callProc`), rows as records (`FromRow`) | stored procedures |
| [HDBC-mssql](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/hdbc/src/WpLike/Backend) | SQL strings with `?` (`quickQuery'`), rows as `[SqlValue]` | stored procedures (`EXEC ... @a = ?`) |
| [HRR](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/hrr/src/WpLike/Backend) | typed `Relation`s: joins, aggregates, window functions, subqueries | `insertValue`, `update`, `delete` on the tables |
| [persistent-mssql](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/persistent/src/WpLike/Backend) | entities: `get`, `getMany`, `selectList`, `count`; `rawSql` for aggregates | `insert`, `update`, `updateWhere`, `delete`, `deleteWhere` on the tables |
| [beam-mssql](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/beam/src/WpLike/Backend) | typed queries: `related_` / `leftJoin_` joins, `aggregate_`, `COUNT(*) OVER ()` with `withWindow_`, `exists_` | `insert`, `update`, `delete` on the tables, with `OUTPUT INSERTED` (`runInsertReturningList`) |

The API, the authentication and the routing are shared
([`core`](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/core/src/WpLike)).
A backend is a value of the record `Repo` (a function for each operation of
the database), so the five can be compared function by function.

## Where to look

- **Calling stored procedures** (mssql-simple):
  `MssqlSimple.hs` has one function per procedure, `MssqlSimple/Rows.hs` the
  `FromRow` instances of their result sets, `MssqlSimple/Db.hs` the pool.
- **Transactions with HDBC**: `HDBC/Db.hs` commits at the end of a request
  and rolls back on an exception (HDBC-mssql is always in a transaction).
- **A realistic HRR schema**: `HRR/Table/*.hs` (one module per table),
  `HRR/Read.hs` (paging with `OFFSET ... FETCH`, counts with window
  functions), `HRR/Write.hs` (the rewriting of `UPDATE` and `DELETE` for SQL
  Server, `lastInsertId`).
- **persistent on existing tables**: `Persistent/Schema.hs` maps entities to
  tables made by SQL scripts (no migration), with `IDENTITY` keys and
  `LIKE` filters.
- **beam on existing tables**: `Beam/Schema.hs` names the tables and columns
  with `setEntityName` / `modifyTableFields`; `Beam.hs` has the queries
  (paging with `offset_` / `limit_`, counts with window functions, `exists_`
  for the checks of duplicates). `WP_LIKE_BEAM_DEBUG=1` prints each statement.
- **Business rules outside the database**: the backends that write tables
  directly check in Haskell (`core/WpLike/Rules.hs`) what the stored
  procedures check in SQL; `server/test/rules.sh` compares the two.

## The database

The [`sql/`](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/sql)
directory has the schema (`app`), the stored procedures, the roles and the
[tSQLt](https://tsqlt.org/) unit tests:

- `READ_COMMITTED_SNAPSHOT`: reads do not wait for writes;
- column-level `DENY` of the password hashes; sessions only through
  procedures;
- the one invariant across rows ("at least one active administrator") is
  kept with `UPDLOCK`, and with an equivalent update in the backends that
  cannot write lock hints.

## Running it

You need Docker (or another SQL Server), GHC 9.4 or later and cabal.

```bash
git clone https://github.com/mitsuji/haskell-mssql-wp-like.git
cd haskell-mssql-wp-like
```

```bash
docker run -d --name mssql -e ACCEPT_EULA=Y -e 'MSSQL_SA_PASSWORD=<YourStrong@Passw0rd>' \
  -p 1433:1433 mcr.microsoft.com/mssql/server:2022-latest
```

Create the database. `SQLCMD_CONTAINER` runs the `sqlcmd` of the container;
`APP_PASSWORD` and `WRITER_PASSWORD` are the passwords of the two logins
that the server uses:

```bash
cd sql
SQLCMD_CONTAINER=mssql SQLCMDPASSWORD='<YourStrong@Passw0rd>' \
  APP_PASSWORD='<web password>' WRITER_PASSWORD='<writer password>' ./setup.sh
```

Start the server with a backend:

```bash
cd ../server
WP_LIKE_DB_PASSWORD='<web password>' ./run.sh mssql-simple       # or hdbc
WP_LIKE_DB_PASSWORD='<writer password>' ./run.sh persistent      # or hrr, beam
```

Open `http://localhost:3000/` (the blog) and `http://localhost:3000/admin`
(the admin panel; the first user is `admin` / `admin`). The first run builds
the backend, which takes a while.

`server/test/all-backends.sh` recreates the database and runs the API,
end-to-end and business-rule tests for each backend. See the
[README](https://github.com/mitsuji/haskell-mssql-wp-like#readme) for the
details.
