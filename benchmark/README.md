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
| msodbcsql18 select | 198 | 329 | 522 | 547 | 1060 |
| FreeTDS (db-lib) select | 181 | 345 | 471 | 513 | 955 |
| odbc (Haskell) select | 2247 | 2847 | 3149 | 3465 | 9707 |
| mssql-simple select | 314 | 500 | 768 | 889 | 2568 |
| msodbcsql18 insert | 185 | 269 | 365 | 384 | 746 |
| msodbcsql18 insert, prepared | 171 | 269 | 357 | 359 | 658 |
| FreeTDS (db-lib) insert | 258 | 412 | 646 | 662 | 1190 |
| odbc (Haskell) insert | 509 | 643 | 887 | 1155 | 2190 |
| mssql-simple insert | 341 | 437 | 609 | 813 | 1352 |
| msodbcsql18 insert, array of parameters | 15 | 30 | 42 | 51 | 134 |
| mssql-simple insert, TVP | 35 | 55 | 70 | 88 | 188 |
| FreeTDS (db-lib) bulk copy | 9 | 14 | 23 | 31 | 69 |
| mssql-simple bulkInsert | 44 | 79 | 107 | 141 | 318 |

With TLS (`BENCH_TLS=1`, the whole session encrypted):

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 select | 211 | 397 | 580 | 646 | 1403 |
| FreeTDS (db-lib) select | 191 | 317 | 480 | 540 | 1049 |
| odbc (Haskell) select | 2233 | 2863 | 3202 | 3675 | 9798 |
| mssql-simple select | 778 | 883 | 1467 | 1901 | 4740 |
| msodbcsql18 insert | 262 | 333 | 441 | 458 | 981 |
| msodbcsql18 insert, prepared | 218 | 312 | 434 | 453 | 893 |
| FreeTDS (db-lib) insert | 274 | 449 | 710 | 677 | 1175 |
| odbc (Haskell) insert | 548 | 676 | 935 | 1250 | 2296 |
| mssql-simple insert | 431 | 564 | 802 | 1020 | 1693 |
| msodbcsql18 insert, array of parameters | 16 | 29 | 44 | 57 | 126 |
| mssql-simple insert, TVP | 82 | 100 | 110 | 134 | 240 |
| FreeTDS (db-lib) bulk copy | 9 | 15 | 21 | 31 | 71 |
| mssql-simple bulkInsert | 91 | 97 | 125 | 155 | 350 |

SQL Server 2022 (16.0.4325.4, Developer Edition) in a container on the same
machine as the clients: 4 vCPUs (Intel Xeon @ 2.30GHz), so the server and the
clients share the CPUs and the figures for several threads are those of the
whole machine. msodbcsql18 18.7.2.1, FreeTDS 1.3.17, unixODBC 2.3.12, GHC
9.4.7 with `+RTS -N4`, mssql-simple 0.7.6.1 (ms-tds 0.5.3.0), odbc 0.3.0,
tls 1.6.0. December 2026.

The server allows TLS 1.2 only. With TLS 1.3 allowed as well, FreeTDS and
msodbcsql18 chose TLS 1.3 for a TDS 7.4 connection and their logins did not
complete (mssql-simple uses TLS 1.2 there).

mssql-simple 0.7.6.0 with ms-tds 0.5.2.0 took 990 ms (without TLS) and 900 ms
(with TLS) for the select with one thread; ms-tds 0.5.3.0 decodes the rows
faster, and mssql-simple 0.7.6.1 converts them faster. The other benchmarks
did not change.
