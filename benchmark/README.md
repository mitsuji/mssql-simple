# Benchmarks

mssql-simple against the C clients of SQL Server and the odbc package of
Haskell: reading a table of 300,024 rows and writing 1000 rows, on 1 to 10
connections at once.

| Client | Language | Implementation of TDS |
|---|---|---|
| [Microsoft ODBC Driver 18 for SQL Server](https://learn.microsoft.com/sql/connect/odbc/microsoft-odbc-driver-for-sql-server) (msodbcsql18) | C, through unixODBC | Microsoft's |
| [FreeTDS](https://www.freetds.org/) | C, with db-lib (its own API) | FreeTDS |
| [odbc](https://hackage.haskell.org/package/odbc) | Haskell, over msodbcsql18 | Microsoft's |
| mssql-simple | Haskell | its own (ms-tds) |

## What is measured

Each program opens one connection per thread, then starts the clock, lets
every thread do its work at once and stops the clock when the last one is
done. The time of the connections is not included.

- **select**: `SELECT * FROM dbo.employees`, 300,024 rows of 6 columns (int,
  date, nvarchar, nchar), in the shape of the employees sample database of
  MySQL. Every column of every row is converted to a value of the language
  (`SQLBindCol` in C, a tuple in Haskell); the rows are counted, not kept.
- **insert**: 1000 rows into a table of 12 columns (int, bigint, smallint,
  bit, float, decimal(18,4), nvarchar with Japanese text, varchar, date,
  datetime2, and NULLs), in a transaction. The values are the same for every
  client (see `c/bench.h`), and were checked to be stored the same.

| Benchmark | How |
|---|---|
| msodbcsql18 insert | `SQLExecDirect` with parameters, a row at a time (`sp_executesql`) |
| msodbcsql18 insert, prepared | `SQLPrepare` once, `SQLExecute` a row at a time (`sp_prepare` / `sp_execute`) |
| msodbcsql18 insert, array of parameters | the 1000 rows in one `SQLExecute` (`SQL_ATTR_PARAMSET_SIZE`) |
| FreeTDS insert | a statement a row, the values in the SQL text (db-lib has no parameters) |
| FreeTDS bulk copy | `bcp_sendrow` |
| odbc insert | `exec` a row at a time (the package sends text as parameters and writes the other values into the SQL text) |
| mssql-simple insert | `execute` a row at a time (`sp_executesql`) |
| mssql-simple insert, TVP | one `INSERT ... SELECT` from a table-valued parameter of the 1000 rows |
| mssql-simple bulkInsert | `bulkInsert` (Bulk Load, as `bcp`) |

## Running

```bash
./build.sh
```

```bash
MSSQL_HOST=... MSSQL_PASSWORD=... ./run.sh
```

- `sql/setup.sql` creates the database `bench` (run it once with `sqlcmd -i`).
- `build.sh` needs a C compiler, unixODBC (`unixodbc-dev`), msodbcsql18,
  FreeTDS (`freetds-dev`) and cabal. The Haskell programs are built against
  the mssql-simple of this repository.
- `run.sh` runs each benchmark 10 times (`RUNS`) for 1, 2, 3, 4 and 10
  threads (`THREADS`) and prints the medians in milliseconds as a Markdown
  table. `BENCH_TLS=1` encrypts the whole session; otherwise only the login
  is encrypted. It empties `dbo.inserts` before each insert with `sqlcmd`
  (`SQLCMD`).
- `./run.sh "mssql-simple-bench select"` runs one benchmark.
  `mssql-simple-bench select-raw` reads the rows without converting them
  (`nextRow`), to tell the decoding of the response from the conversion.

## Results

Median wall time in milliseconds over 10 runs, without TLS:

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 select | 172 | 299 | 330 | 375 | 988 |
| FreeTDS (db-lib) select | 166 | 233 | 302 | 351 | 848 |
| odbc (Haskell) select | 1945 | 2538 | 3309 | 3931 | 8939 |
| mssql-simple select | 990 | 1151 | 1530 | 1808 | 5702 |
| msodbcsql18 insert | 206 | 300 | 355 | 414 | 837 |
| msodbcsql18 insert, prepared | 182 | 278 | 319 | 411 | 794 |
| FreeTDS (db-lib) insert | 286 | 466 | 529 | 673 | 1110 |
| odbc (Haskell) insert | 491 | 580 | 893 | 1180 | 2190 |
| mssql-simple insert | 326 | 439 | 623 | 858 | 1483 |
| msodbcsql18 insert, array of parameters | 15 | 25 | 29 | 40 | 115 |
| mssql-simple insert, TVP | 30 | 55 | 66 | 78 | 168 |
| FreeTDS (db-lib) bulk copy | 8 | 13 | 23 | 32 | 79 |
| mssql-simple bulkInsert | 45 | 86 | 102 | 140 | 362 |

With TLS (`BENCH_TLS=1`, the whole session encrypted):

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 select | 168 | 369 | 349 | 491 | 1190 |
| FreeTDS (db-lib) select | 203 | 297 | 288 | 322 | 889 |
| odbc (Haskell) select | 1922 | 2800 | 3220 | 3734 | 8852 |
| mssql-simple select | 900 | 1141 | 1797 | 2526 | 7081 |
| msodbcsql18 insert | 232 | 364 | 432 | 533 | 1022 |
| FreeTDS (db-lib) insert | 271 | 469 | 525 | 676 | 1213 |
| mssql-simple insert | 470 | 583 | 826 | 1051 | 1784 |
| msodbcsql18 insert, array of parameters | 13 | 25 | 33 | 47 | 126 |
| mssql-simple insert, TVP | 77 | 101 | 110 | 131 | 264 |
| FreeTDS (db-lib) bulk copy | 9 | 15 | 25 | 32 | 67 |
| mssql-simple bulkInsert | 89 | 108 | 134 | 164 | 381 |

SQL Server 2022 (16.0.4325.4, Developer Edition) in a container on the same
machine as the clients: 4 vCPUs (Intel Xeon @ 2.30GHz), so the server and the
clients share the CPUs and the figures for several threads are those of the
whole machine. msodbcsql18 18.7.2.1, FreeTDS 1.3.17, unixODBC 2.3.12, GHC
9.4.7 with `+RTS -N4`, mssql-simple 0.7.6.0 (ms-tds 0.5.2.0), odbc 0.3.0,
tls 1.6.0. December 2026.

The server allows TLS 1.2 only. With TLS 1.3 allowed as well, FreeTDS and
msodbcsql18 chose TLS 1.3 for a TDS 7.4 connection and their logins did not
complete (mssql-simple uses TLS 1.2 there).
