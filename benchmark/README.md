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
  table. The benchmarks take turns (every benchmark once, then every
  benchmark again ...), so that the changes of the load of the machine fall
  on all of them alike. `BENCH_TLS=1` encrypts the whole session; otherwise only the login
  is encrypted. It empties `dbo.inserts` before each insert with `sqlcmd`
  (`SQLCMD`).
- `./run.sh "mssql-simple-bench select"` runs one benchmark.
  `mssql-simple-bench select-raw` reads the rows without converting them
  (`nextRow`), to tell the decoding of the response from the conversion.

## Results

Median wall time in milliseconds over 10 runs, without TLS:

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 select | 176 | 200 | 324 | 334 | 913 |
| FreeTDS (db-lib) select | 154 | 234 | 326 | 421 | 1023 |
| odbc (Haskell) select | 2130 | 3332 | 3169 | 3447 | 9746 |
| mssql-simple select | 253 | 420 | 622 | 762 | 2676 |
| msodbcsql18 insert | 228 | 294 | 350 | 420 | 831 |
| msodbcsql18 insert, prepared | 202 | 249 | 330 | 387 | 772 |
| FreeTDS (db-lib) insert | 303 | 383 | 483 | 508 | 1224 |
| odbc (Haskell) insert | 555 | 666 | 932 | 1301 | 2219 |
| mssql-simple insert | 352 | 480 | 715 | 861 | 1556 |
| msodbcsql18 insert, array of parameters | 15 | 22 | 37 | 55 | 130 |
| mssql-simple insert, TVP | 40 | 69 | 78 | 122 | 282 |
| FreeTDS (db-lib) bulk copy | 9 | 18 | 29 | 40 | 87 |
| mssql-simple bulkInsert | 61 | 110 | 134 | 174 | 366 |

With TLS (`BENCH_TLS=1`, the whole session encrypted):

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 select | 209 | 246 | 436 | 395 | 1051 |
| FreeTDS (db-lib) select | 144 | 211 | 332 | 413 | 960 |
| odbc (Haskell) select | 1926 | 2841 | 3353 | 3838 | 9625 |
| mssql-simple select | 631 | 729 | 1120 | 1609 | 4131 |
| msodbcsql18 insert | 243 | 325 | 413 | 614 | 1026 |
| msodbcsql18 insert, prepared | 235 | 301 | 391 | 445 | 919 |
| FreeTDS (db-lib) insert | 305 | 346 | 455 | 504 | 1082 |
| odbc (Haskell) insert | 593 | 715 | 1026 | 1357 | 2474 |
| mssql-simple insert | 771 | 633 | 1086 | 1416 | 2478 |
| msodbcsql18 insert, array of parameters | 17 | 21 | 41 | 50 | 136 |
| mssql-simple insert, TVP | 81 | 115 | 115 | 138 | 272 |
| FreeTDS (db-lib) bulk copy | 9 | 21 | 26 | 35 | 77 |
| mssql-simple bulkInsert | 95 | 114 | 138 | 177 | 390 |

SQL Server 2022 (16.0.4325.4, Developer Edition) in a container on the same
machine as the clients: 4 vCPUs (Intel Xeon @ 2.30GHz), so the server and the
clients share the CPUs and the figures for several threads are those of the
whole machine. msodbcsql18 18.7.2.1, FreeTDS 1.3.17, unixODBC 2.3.12, GHC
9.4.7 with `+RTS -N4`, mssql-simple 0.8.0.0 (ms-tds 0.6.0.0), odbc 0.3.0,
tls 1.6.0. December 2026.

The server allows TLS 1.2 only. With TLS 1.3 allowed as well, FreeTDS and
msodbcsql18 chose TLS 1.3 for a TDS 7.4 connection and their logins did not
complete (mssql-simple uses TLS 1.2 there).

The select with one thread took 990 ms (without TLS) and 900 ms (with TLS)
with mssql-simple 0.7.6.0 and ms-tds 0.5.2.0, and 314 ms and 778 ms with
mssql-simple 0.7.6.1 and ms-tds 0.5.3.0. ms-tds 0.6 hands the values over as
slices of the received packets (strict `ByteString`) and converts the common
types without exceptions, and mssql-simple 0.8 converts the rows with them.
The writes did not change; on this machine they vary between runs (the
insert of mssql-simple with TLS and one thread took 470 ms and 771 ms in two
runs of the same programs).
