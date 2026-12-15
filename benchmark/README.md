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
| msodbcsql18 select | 167 | 244 | 306 | 443 | 959 |
| FreeTDS (db-lib) select | 179 | 262 | 308 | 406 | 911 |
| odbc (Haskell) select | 2011 | 2329 | 3247 | 3392 | 9451 |
| mssql-simple select | 311 | 360 | 657 | 742 | 2066 |
| msodbcsql18 insert | 222 | 256 | 369 | 414 | 786 |
| msodbcsql18 insert, prepared | 213 | 238 | 343 | 386 | 757 |
| FreeTDS (db-lib) insert | 315 | 380 | 501 | 663 | 1182 |
| odbc (Haskell) insert | 592 | 573 | 1068 | 1296 | 2122 |
| mssql-simple insert | 396 | 390 | 670 | 803 | 1348 |
| msodbcsql18 insert, array of parameters | 14 | 24 | 39 | 52 | 113 |
| mssql-simple insert, TVP | 41 | 54 | 74 | 82 | 185 |
| FreeTDS (db-lib) bulk copy | 8 | 13 | 22 | 27 | 73 |
| mssql-simple bulkInsert | 50 | 78 | 110 | 136 | 296 |

With TLS (`BENCH_TLS=1`, the whole session encrypted):

| threads | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 select | 168 | 337 | 391 | 504 | 1050 |
| FreeTDS (db-lib) select | 169 | 298 | 356 | 412 | 896 |
| odbc (Haskell) select | 1937 | 2542 | 3001 | 3504 | 8963 |
| mssql-simple select | 623 | 769 | 1189 | 1542 | 3465 |
| msodbcsql18 insert | 215 | 314 | 407 | 495 | 896 |
| msodbcsql18 insert, prepared | 211 | 305 | 390 | 456 | 841 |
| FreeTDS (db-lib) insert | 259 | 429 | 503 | 621 | 1130 |
| odbc (Haskell) insert | 518 | 674 | 1017 | 1260 | 2257 |
| mssql-simple insert | 413 | 548 | 832 | 996 | 1596 |
| msodbcsql18 insert, array of parameters | 14 | 25 | 39 | 49 | 116 |
| mssql-simple insert, TVP | 76 | 98 | 116 | 127 | 236 |
| FreeTDS (db-lib) bulk copy | 8 | 14 | 25 | 28 | 66 |
| mssql-simple bulkInsert | 68 | 89 | 124 | 140 | 331 |

SQL Server 2022 (16.0.4325.4, Developer Edition) in a container on the same
machine as the clients: 4 vCPUs (Intel Xeon @ 2.30GHz), so the server and the
clients share the CPUs and the figures for several threads are those of the
whole machine. msodbcsql18 18.7.2.1, FreeTDS 1.3.17, unixODBC 2.3.12, GHC
9.4.7 with `+RTS -N4`, mssql-simple 0.8.0.0 (ms-tds 0.6.0.0), odbc 0.3.0,
tls 1.6.0. December 2026.

The server allows TLS 1.2 only. With TLS 1.3 allowed as well, FreeTDS and
msodbcsql18 chose TLS 1.3 for a TDS 7.4 connection and their logins did not
complete (mssql-simple uses TLS 1.2 there).

The figures of a run depend on the load of the machine: the programs take
turns so that the clients of one table can be compared, but the tables of
two runs (on two days, say) can differ by 30% or more. Run side by side in
the same way, mssql-simple 0.8.0.0 (ms-tds 0.6.0.0) used about 30% less CPU
time than 0.7.6.1 (ms-tds 0.5.3.0) for the select with one thread (0.55 s
against 0.78 s), and the same for the writes.
