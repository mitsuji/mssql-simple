---
title: Performance
nav_order: 10
---

# Performance
{: .no_toc }

mssql-simple against the C clients of SQL Server and the odbc package of
Haskell: reading a table of 300,024 rows and writing 1000 rows, on 1 to 10
connections at once. The programs, the data and the script are in
[`benchmark`](https://github.com/mitsuji/mssql-simple/tree/master/benchmark).
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## The clients

| Client | Language | Implementation of TDS |
|---|---|---|
| [Microsoft ODBC Driver 18 for SQL Server](https://learn.microsoft.com/sql/connect/odbc/microsoft-odbc-driver-for-sql-server) (msodbcsql18) | C, through unixODBC | Microsoft's |
| [FreeTDS](https://www.freetds.org/) | C, with db-lib (its own API) | FreeTDS |
| [odbc](https://hackage.haskell.org/package/odbc) | Haskell, over msodbcsql18 | Microsoft's |
| mssql-simple | Haskell | its own (ms-tds) |

## What is measured

Each program opens one connection per thread, then starts the clock, lets
every thread do its work at once and stops the clock when the last one is
done. The time of the connections is not included. The figures are the
medians of 10 runs, in milliseconds.

| Benchmark | What it does |
|---|---|
| select | `SELECT * FROM dbo.employees`: 300,024 rows of 6 columns (int, date, nvarchar, nchar). Every column of every row is converted to a value of the language (`SQLBindCol` in C, a tuple in Haskell) |
| insert | 1000 rows into a table of 12 columns (int, bigint, smallint, bit, float, decimal, nvarchar with Japanese text, varchar, date, datetime2, and NULLs), in a transaction |

The ways of inserting:

| Benchmark | How |
|---|---|
| msodbcsql18 insert | `SQLExecDirect` with parameters, a row at a time |
| msodbcsql18 insert, prepared | `SQLPrepare` once, `SQLExecute` a row at a time |
| msodbcsql18 insert, array of parameters | the 1000 rows in one `SQLExecute` |
| FreeTDS insert | a statement a row, the values in the SQL text (db-lib has no parameters) |
| FreeTDS bulk copy | `bcp_sendrow` |
| odbc insert | `exec` a row at a time |
| mssql-simple insert | `execute` a row at a time |
| mssql-simple insert, TVP | one `INSERT ... SELECT` from a [table-valued parameter](mssql-simple#table-valued-parameters) of the 1000 rows |
| mssql-simple bulkInsert | [`bulkInsert`](mssql-simple#bulk-load) (Bulk Load, as `bcp`) |

## Reading

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 | 167 | 244 | 306 | 443 | 959 |
| FreeTDS | 179 | 262 | 308 | 406 | 911 |
| odbc (Haskell) | 2011 | 2329 | 3247 | 3392 | 9451 |
| mssql-simple | 311 | 360 | 657 | 742 | 2066 |

mssql-simple takes about 1.7 to 1.9 times as long as the C clients with one
thread, and is about 6.5 times as fast as the odbc package.

## Writing

A row at a time:

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 | 222 | 256 | 369 | 414 | 786 |
| msodbcsql18, prepared | 213 | 238 | 343 | 386 | 757 |
| FreeTDS | 315 | 380 | 501 | 663 | 1182 |
| odbc (Haskell) | 592 | 573 | 1068 | 1296 | 2122 |
| mssql-simple | 396 | 390 | 670 | 803 | 1348 |

The 1000 rows at once:

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18, array of parameters | 14 | 24 | 39 | 52 | 113 |
| FreeTDS, bulk copy | 8 | 13 | 22 | 27 | 73 |
| mssql-simple, TVP | 41 | 54 | 74 | 82 | 185 |
| mssql-simple, bulkInsert | 50 | 78 | 110 | 136 | 296 |

A row at a time, most of the time is that of the round trips to the server.
To write many rows, send them at once: with a table-valued parameter or
`bulkInsert`, mssql-simple writes the 1000 rows 8 to 10 times as fast as with
`execute` a row at a time.

## With TLS

The figures above encrypt only the login. With the whole session encrypted
(`EncryptMandatory`), mssql-simple with one thread:

| Benchmark | Login only | Whole session |
|---|---:|---:|
| select | 311 | 623 |
| insert | 396 | 413 |
| insert, TVP | 41 | 76 |
| bulkInsert | 50 | 68 |

## Environment

SQL Server 2022 (16.0.4325.4, Developer Edition) in a container on the same
machine as the clients: 4 vCPUs (Intel Xeon @ 2.30GHz), so the server and the
clients share the CPUs and the figures for several threads are those of the
whole machine. mssql-simple 0.8.0.0, ms-tds 0.6.0.0, tls 1.6.0, GHC 9.4.7
with `+RTS -N4`; msodbcsql18 18.7.2.1, unixODBC 2.3.12, FreeTDS 1.3.17,
odbc 0.3.0. December 2026. The programs take turns, so the figures of a
table can be compared; from day to day they can differ by 30% or more with
the load of the machine.

The server allows TLS 1.2 only: with TLS 1.3 allowed as well, FreeTDS and
msodbcsql18 chose TLS 1.3 for a TDS 7.4 connection and their logins did not
complete.
