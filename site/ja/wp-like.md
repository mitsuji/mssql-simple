---
title: サンプルアプリ（wp-like）
parent: 日本語
nav_order: 10
---

# サンプルアプリ：wp-like
{: .no_toc }

Haskell と SQL Server で書いた、WordPress 風の小さなブログです。公開サイトと管理画面があります。データベースへのアクセスを
mssql-simple、HDBC-mssql、HRR、persistent-mssql、beam-mssql の **5 通り**で書いていて、サーバーの起動時に一つを選びます。どれを選んでもアプリケーションは同じように動きます。
[GitHub: mitsuji/haskell-mssql-wp-like](https://github.com/mitsuji/haskell-mssql-wp-like)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## 見どころ {#what-it-shows}

このサイトのガイドは、1 つのテーブルに対する操作を一つずつ示しています。wp-like は、それぞれのライブラリを実際のアプリケーションの中で示します。

- ユーザー、セッション、投稿、カテゴリ、投稿とカテゴリの多対多の関係。ページング、絞り込み、件数
- Web サーバー（[Scotty](https://hackage.haskell.org/package/scotty)）のリクエストが共有する接続プール
- リクエストごとに一つのトランザクションと、業務エラーから HTTP ステータスへの変換
- 最小権限のログイン：Web 用のログインはストアドプロシージャの実行と読み取りしかできません。テーブルへの書き込みはプロシージャ経由だけで、テーブルに直接書くバックエンドは別のログインを使います
- 5 つのバックエンドが同じ結果を返すことを確かめるテスト

## 5 つのバックエンド {#the-five-backends}

| バックエンド | 読み取り | 書き込み |
|---|---|---|
| [mssql-simple](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/mssql-simple/src/WpLike/Backend) | ストアドプロシージャ（`callProc`）。行はレコード（`FromRow`） | ストアドプロシージャ |
| [HDBC-mssql](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/hdbc/src/WpLike/Backend) | `?` を使う SQL 文字列（`quickQuery'`）。行は `[SqlValue]` | ストアドプロシージャ（`EXEC ... @a = ?`） |
| [HRR](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/hrr/src/WpLike/Backend) | 型付きの `Relation`：結合、集計、ウィンドウ関数、サブクエリ | テーブルへの `insertValue`、`update`、`delete` |
| [persistent-mssql](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/persistent/src/WpLike/Backend) | エンティティ：`get`、`getMany`、`selectList`、`count`。集計は `rawSql` | テーブルへの `insert`、`update`、`updateWhere`、`delete`、`deleteWhere` |
| [beam-mssql](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/beam/src/WpLike/Backend) | 型付きのクエリ：`related_` / `leftJoin_` による結合、`aggregate_`、`withWindow_` による `COUNT(*) OVER ()`、`exists_` | テーブルへの `insert`、`update`、`delete`。`OUTPUT INSERTED`（`runInsertReturningList`）で結果を受け取ります |

API、認証、ルーティングは共通です（[`core`](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/server/core/src/WpLike)）。
バックエンドはレコード `Repo`（データベースの操作ごとの関数）の値なので、5 つを関数単位で見比べられます。

## 読みどころ {#where-to-look}

- **ストアドプロシージャの呼び出し**（mssql-simple）：`MssqlSimple.hs` にプロシージャごとの関数、`MssqlSimple/Rows.hs`
  に結果セットの `FromRow` インスタンス、`MssqlSimple/Db.hs` にプールがあります。
- **HDBC でのトランザクション**：`HDBC/Db.hs` はリクエストの終わりでコミットし、例外のときロールバックします（HDBC-mssql は常にトランザクションの中にあります）。
- **実践的な HRR のスキーマ**：`HRR/Table/*.hs`（テーブルごとのモジュール）、`HRR/Read.hs`（`OFFSET ... FETCH` によるページング、ウィンドウ関数による件数）、
  `HRR/Write.hs`（SQL Server 向けの `UPDATE` と `DELETE` の書き換え、`lastInsertId`）。
- **既存のテーブルに persistent を使う**：`Persistent/Schema.hs` は、SQL スクリプトで作ったテーブルにエンティティを対応させています（マイグレーションなし）。
  `IDENTITY` のキーや `LIKE` のフィルタもあります。
- **既存のテーブルに beam を使う**：`Beam/Schema.hs` は `setEntityName` / `modifyTableFields` でテーブル名と列名を指定しています。
  `Beam.hs` にクエリがあります（`offset_` / `limit_` によるページング、ウィンドウ関数による件数、重複の確認に使う `exists_`）。
  `WP_LIKE_BEAM_DEBUG=1` で各文を表示します。
- **データベースの外の業務ルール**：テーブルに直接書くバックエンドは、ストアドプロシージャが SQL で確かめていることを Haskell（`core/WpLike/Rules.hs`）で確かめます。
  `server/test/rules.sh` がその二つを比べます。

## データベース {#the-database}

[`sql/`](https://github.com/mitsuji/haskell-mssql-wp-like/tree/master/sql) には、スキーマ（`app`）、ストアドプロシージャ、ロール、
[tSQLt](https://tsqlt.org/) の単体テストがあります。

- `READ_COMMITTED_SNAPSHOT`：読み取りが書き込みを待ちません
- パスワードハッシュは列単位の `DENY`。セッションはプロシージャ経由だけ
- 複数の行にまたがる唯一の不変条件（「有効な管理者が少なくとも 1 人いる」）は `UPDLOCK` で守り、ロックヒントを書けないバックエンドでは同等の更新で守ります

## 動かし方 {#running-it}

Docker（またはほかの SQL Server）、GHC 9.4 以降、cabal が必要です。

```bash
git clone https://github.com/mitsuji/haskell-mssql-wp-like.git
cd haskell-mssql-wp-like
```

```bash
docker run -d --name mssql -e ACCEPT_EULA=Y -e 'MSSQL_SA_PASSWORD=<YourStrong@Passw0rd>' \
  -p 1433:1433 mcr.microsoft.com/mssql/server:2022-latest
```

データベースを作ります。`SQLCMD_CONTAINER` はコンテナの `sqlcmd` を使う指定で、`APP_PASSWORD` と `WRITER_PASSWORD`
はサーバーが使う 2 つのログインのパスワードです。

```bash
cd sql
SQLCMD_CONTAINER=mssql SQLCMDPASSWORD='<YourStrong@Passw0rd>' \
  APP_PASSWORD='<web password>' WRITER_PASSWORD='<writer password>' ./setup.sh
```

バックエンドを選んでサーバーを起動します。

```bash
cd ../server
WP_LIKE_DB_PASSWORD='<web password>' ./run.sh mssql-simple       # または hdbc
WP_LIKE_DB_PASSWORD='<writer password>' ./run.sh persistent      # または hrr、beam
```

`http://localhost:3000/`（ブログ）と `http://localhost:3000/admin`（管理画面。最初のユーザーは `admin` / `admin`）を開きます。
初回はバックエンドのビルドに時間がかかります。

`server/test/all-backends.sh` は、バックエンドごとにデータベースを作り直し、API、エンドツーエンド、業務ルールのテストを実行します。
詳しくは [README](https://github.com/mitsuji/haskell-mssql-wp-like#readme) を見てください。
