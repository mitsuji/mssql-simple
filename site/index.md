---
title: Home
layout: home
nav_order: 1
permalink: /
---

# Haskell for SQL Server

Pure Haskell libraries for **Microsoft SQL Server** and **Azure SQL** —
no ODBC driver, no FreeTDS, no C library. They speak the TDS protocol
directly, encrypt the whole session with TLS and validate the server
certificate, and support Microsoft Entra ID (Azure AD) authentication.
{: .fs-5 .fw-300 }

[Get started](getting-started){: .btn .btn-primary .fs-5 .mb-4 .mb-md-0 .mr-2 }
[View on GitHub](https://github.com/mitsuji/mssql-simple){: .btn .fs-5 .mb-4 .mb-md-0 }

---

## The libraries

| Package | What it is | Use it when |
|---|---|---|
| [mssql-simple](mssql-simple) | SQL with parameters, rows to records, stored procedures, table-valued parameters, bulk load, streaming | You write SQL yourself. The core library: the others are built on it |
| [HDBC-mssql](hdbc-mssql) | A driver for [HDBC](https://hackage.haskell.org/package/HDBC) | You use HDBC, or [HRR (relational-record)](https://hackage.haskell.org/package/relational-query-HDBC) for typed queries |
| [persistent-mssql](persistent-mssql) | A backend for [persistent](https://hackage.haskell.org/package/persistent) | You use persistent (Yesod, Servant ...) entities and migrations |
| [beam-mssql](beam-mssql) | A backend for [beam](https://haskell-beam.github.io/beam/) | You write typed queries (joins, aggregates, window functions) in Haskell, with beam-migrate |
| [mssql-simple-entra](entra) | Microsoft Entra ID tokens: managed identity, workload identity, service principal, Azure CLI | You connect to Azure SQL without a password |
| [ms-tds](ms-tds) | The TDS protocol: messages, types, TLS transport | You build your own client (the other libraries use it) |

```
                     your application
        +--------------+------------------+-----------------+
        | HDBC / HRR   | persistent       | beam            |
        | HDBC-mssql   | persistent-mssql | beam-mssql      |
        +--------------+------------------+-----------------+
        | mssql-simple     (+ mssql-simple-entra: Entra ID) |
        +---------------------------------------------------+
        | ms-tds             (TDS protocol, TLS)            |
        +---------------------------------------------------+
     SQL Server 2008+ / Azure SQL Database / Managed Instance
```

All of them are on [Hackage](https://hackage.haskell.org/packages/search?terms=mssql),
and all but beam-mssql are in [Stackage](https://www.stackage.org/).

## A taste

{% include snippets/simple/insert.md %}

{% include snippets/simple/select.md %}

The examples on this site are complete programs in
[`site/examples`](https://github.com/mitsuji/mssql-simple/tree/master/site/examples),
built and run against SQL Server by CI, so they work with the released
versions of the libraries.

## Features

- **Security**: the whole session is encrypted (TLS 1.2, or TLS 1.3 with TDS 8.0
  strict encryption); the server certificate and host name are validated.
- **Azure SQL**: Entra ID authentication, the Redirect connection policy,
  retries of transient errors.
- **Types**: `nvarchar`, `varchar` in the code page of its collation, `decimal`,
  `date` / `time` / `datetime2` / `datetimeoffset`, `uniqueidentifier`,
  `varbinary(max)`, ... and `NULL` as `Maybe`.
- **Streaming**: large results are processed row by row; requests can be
  cancelled by timeouts and asynchronous exceptions, and the connection stays
  usable.
- **Performance**: reads 300,000 rows in about 1.6 times the time of the C
  clients, and writes many rows at once with table-valued parameters and bulk
  load. See [Performance](performance).
- Tested with SQL Server 2017, 2019, 2022 and Azure SQL Database; GHC 9.2 or later.

## Sample applications

- [haskell-mssql-wp-like](https://github.com/mitsuji/haskell-mssql-wp-like):
  a small WordPress-like blog (Scotty + Vue) whose database access is written
  five times, with mssql-simple, HDBC-mssql, HRR, persistent-mssql and beam-mssql. The same
  API tests pass with each of them. See [the sample app](wp-like).
