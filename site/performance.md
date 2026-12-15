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
| msodbcsql18 | 176 | 200 | 324 | 334 | 913 |
| FreeTDS | 154 | 234 | 326 | 421 | 1023 |
| odbc (Haskell) | 2130 | 3332 | 3169 | 3447 | 9746 |
| mssql-simple | 253 | 420 | 622 | 762 | 2676 |

mssql-simple takes about 1.4 to 1.6 times as long as the C clients with one
thread, and is about 8 times as fast as the odbc package.

## Writing

A row at a time:

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 | 228 | 294 | 350 | 420 | 831 |
| msodbcsql18, prepared | 202 | 249 | 330 | 387 | 772 |
| FreeTDS | 303 | 383 | 483 | 508 | 1224 |
| odbc (Haskell) | 555 | 666 | 932 | 1301 | 2219 |
| mssql-simple | 352 | 480 | 715 | 861 | 1556 |

The 1000 rows at once:

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18, array of parameters | 15 | 22 | 37 | 55 | 130 |
| FreeTDS, bulk copy | 9 | 18 | 29 | 40 | 87 |
| mssql-simple, TVP | 40 | 69 | 78 | 122 | 282 |
| mssql-simple, bulkInsert | 61 | 110 | 134 | 174 | 366 |

A row at a time, most of the time is that of the round trips to the server.
To write many rows, send them at once: with a table-valued parameter or
`bulkInsert`, mssql-simple writes the 1000 rows 6 to 9 times as fast as with
`execute` a row at a time.

## With TLS

The figures above encrypt only the login. With the whole session encrypted
(`EncryptMandatory`), mssql-simple with one thread:

| Benchmark | Login only | Whole session |
|---|---:|---:|
| select | 253 | 631 |
| insert | 352 | 771 |
| insert, TVP | 40 | 81 |
| bulkInsert | 61 | 95 |

The writes vary between runs on this machine: the insert with the whole
session encrypted took 470 ms and 771 ms in two runs of the same program.

## Environment

SQL Server 2022 (16.0.4325.4, Developer Edition) in a container on the same
machine as the clients: 4 vCPUs (Intel Xeon @ 2.30GHz), so the server and the
clients share the CPUs and the figures for several threads are those of the
whole machine. mssql-simple 0.8.0.0, ms-tds 0.6.0.0, tls 1.6.0, GHC 9.4.7
with `+RTS -N4`; msodbcsql18 18.7.2.1, unixODBC 2.3.12, FreeTDS 1.3.17,
odbc 0.3.0. December 2026.

The server allows TLS 1.2 only: with TLS 1.3 allowed as well, FreeTDS and
msodbcsql18 chose TLS 1.3 for a TDS 7.4 connection and their logins did not
complete.
