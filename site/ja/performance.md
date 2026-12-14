---
title: 性能
parent: 日本語
nav_order: 9
---

# 性能
{: .no_toc }

mssql-simple を、SQL Server の C のクライアントと Haskell の odbc パッケージと比べます。
300,024 行の表の読み込みと 1000 行の書き込みを、1〜10 本の接続で同時に行います。
プログラム、データ、実行スクリプトは
[`benchmark`](https://github.com/mitsuji/mssql-simple/tree/master/benchmark) にあります。
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## 比べたクライアント {#the-clients}

| クライアント | 言語 | TDS の実装 |
|---|---|---|
| [Microsoft ODBC Driver 18 for SQL Server](https://learn.microsoft.com/sql/connect/odbc/microsoft-odbc-driver-for-sql-server)（msodbcsql18） | C（unixODBC 経由） | Microsoft |
| [FreeTDS](https://www.freetds.org/) | C（独自の API の db-lib） | FreeTDS |
| [odbc](https://hackage.haskell.org/package/odbc) | Haskell（msodbcsql18 の上） | Microsoft |
| mssql-simple | Haskell | 独自（ms-tds） |

## 計測の方法 {#what-is-measured}

各プログラムはスレッドごとに接続を 1 本開いてから時計を動かし、すべてのスレッドに同時に処理をさせ、
最後のスレッドが終わったところで時計を止めます。接続にかかる時間は含みません。
数値は 10 回の中央値で、単位はミリ秒です。

| ベンチマーク | 内容 |
|---|---|
| select | `SELECT * FROM dbo.employees`：6 列（int、date、nvarchar、nchar）の 300,024 行。すべての行のすべての列を、その言語の値に変換します（C では `SQLBindCol`、Haskell ではタプル） |
| insert | 12 列（int、bigint、smallint、bit、float、decimal、日本語を含む nvarchar、varchar、date、datetime2、NULL）の表に 1000 行を、1 つのトランザクションで書き込みます |

書き込みの方法：

| ベンチマーク | 方法 |
|---|---|
| msodbcsql18 insert | パラメータ付きの `SQLExecDirect` を 1 行ずつ |
| msodbcsql18 insert, prepared | `SQLPrepare` を 1 回、`SQLExecute` を 1 行ずつ |
| msodbcsql18 insert, array of parameters | 1000 行を 1 回の `SQLExecute` で |
| FreeTDS insert | 1 行に 1 文。値は SQL の文字列に埋め込みます（db-lib にはパラメータがありません） |
| FreeTDS bulk copy | `bcp_sendrow` |
| odbc insert | `exec` を 1 行ずつ |
| mssql-simple insert | `execute` を 1 行ずつ |
| mssql-simple insert, TVP | 1000 行の[表値パラメータ](mssql-simple#table-valued-parameters)から 1 回の `INSERT ... SELECT` |
| mssql-simple bulkInsert | [`bulkInsert`](mssql-simple#bulk-load)（`bcp` と同じ Bulk Load） |

## 読み込み {#reading}

| スレッド数 | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 | 198 | 329 | 522 | 547 | 1060 |
| FreeTDS | 181 | 345 | 471 | 513 | 955 |
| odbc（Haskell） | 2247 | 2847 | 3149 | 3465 | 9707 |
| mssql-simple | 314 | 500 | 768 | 889 | 2568 |

1 スレッドでは、mssql-simple は C のクライアントの約 1.6 倍の時間がかかり、odbc パッケージよりは約 7 倍速く読み込みます。

## 書き込み {#writing}

1 行ずつ：

| スレッド数 | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18 | 185 | 269 | 365 | 384 | 746 |
| msodbcsql18, prepared | 171 | 269 | 357 | 359 | 658 |
| FreeTDS | 258 | 412 | 646 | 662 | 1190 |
| odbc（Haskell） | 509 | 643 | 887 | 1155 | 2190 |
| mssql-simple | 341 | 437 | 609 | 813 | 1352 |

1000 行をまとめて：

| スレッド数 | 1 | 2 | 3 | 4 | 10 |
|---|---:|---:|---:|---:|---:|
| msodbcsql18, array of parameters | 15 | 30 | 42 | 51 | 134 |
| FreeTDS, bulk copy | 9 | 14 | 23 | 31 | 69 |
| mssql-simple, TVP | 35 | 55 | 70 | 88 | 188 |
| mssql-simple, bulkInsert | 44 | 79 | 107 | 141 | 318 |

1 行ずつ書き込むと、時間の大半はサーバーとの往復にかかります。多くの行を書き込むときは、まとめて送ってください。
表値パラメータか `bulkInsert` を使うと、mssql-simple は 1000 行を `execute` で 1 行ずつ書き込むより 8〜10 倍速く書き込みます。

## TLS を使う場合 {#with-tls}

上の数値では、ログインだけを暗号化しています。セッション全体を暗号化した（`EncryptMandatory`）場合の、mssql-simple の 1 スレッドの数値です。

| ベンチマーク | ログインだけ | セッション全体 |
|---|---:|---:|
| select | 314 | 778 |
| insert | 341 | 431 |
| insert, TVP | 35 | 82 |
| bulkInsert | 44 | 91 |

## 計測した環境 {#environment}

SQL Server 2022（16.0.4325.4、Developer Edition）を、クライアントと同じマシンのコンテナで動かしました。
4 vCPU（Intel Xeon @ 2.30GHz）をサーバーとクライアントで分け合っているので、複数スレッドの数値はマシン全体の性能を表します。
mssql-simple 0.7.6.1、ms-tds 0.5.3.0、tls 1.6.0、GHC 9.4.7（`+RTS -N4`）、
msodbcsql18 18.7.2.1、unixODBC 2.3.12、FreeTDS 1.3.17、odbc 0.3.0。2026 年 12 月に計測しました。

サーバーは TLS 1.2 だけを許可しています。TLS 1.3 も許可すると、FreeTDS と msodbcsql18 は TDS 7.4 の接続に TLS 1.3 を選び、ログインが終わりませんでした。
