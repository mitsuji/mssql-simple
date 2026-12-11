---
title: ライブラリの比較
parent: 日本語
nav_order: 5
---

# ライブラリの比較
{: .no_toc }

[サンプルのテーブル](getting-started#the-example-database)に対する同じ操作を、それぞれのライブラリで書いたものです。
コードはすべてサンプルプログラムから取っていて、CI が SQL Server に対してビルド・実行しています。
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## どれを使うか {#which-one}

| | mssql-simple | HDBC-mssql | HRR | persistent-mssql |
|---|---|---|---|---|
| 書くもの | SQL | SQL | Haskell（型付きのクエリ） | Haskell（エンティティ、フィルタ）と SQL |
| パラメータ | `@name` | `?` | プレースホルダ | 値 |
| 行の受け取り方 | タプル、レコード（`FromRow`） | `[SqlValue]` | TH が作るレコード | エンティティ |
| トランザクション | `withTransaction` | 常に有効。`commit`（または `optAutoCommit`） | HDBC と同じ | `runSqlPool` ごとに一つ |
| 生成された id | `OUTPUT INSERTED.id` | `OUTPUT` または `lastInsertId` | `lastInsertId` | `insert` が返す |
| ストアドプロシージャ、TVP | [対応](mssql-simple#stored-procedures) | `withRawConnection` 経由 | HDBC-mssql 経由 | `rawSql` で `EXEC`（TVP なし） |
| バルクロード | [`bulkInsert`](mssql-simple#bulk-load) | `withRawConnection` 経由 | HDBC-mssql 経由 | `rawConnection` 経由 |
| マイグレーション | | | | 対応 |

4 つとも同じ `ConnectSettings`（TLS、Entra ID のトークン）で接続します。

## 接続 {#connecting}

mssql-simple：

{% include snippets/simple/connect.md %}

HDBC-mssql：

{% include snippets/hdbc/connect.md %}

HRR：

{% include snippets/hrr/connect.md %}

persistent-mssql：

{% include snippets/persistent/connect.md %}

## 1 行の取得 {#getting-one-row}

mssql-simple：

{% include snippets/simple/select-one.md %}

HDBC-mssql（`toCustomer` が `SqlValue` を変換します。[ガイド](hdbc-mssql#reading-data)を参照）：

{% include snippets/hdbc/select-one.md %}

HRR：

{% include snippets/hrr/select-one.md %}

persistent-mssql：

{% include snippets/persistent/select-one.md %}

## 追加と id の取得 {#inserting-and-getting-the-id}

mssql-simple：

{% include snippets/simple/insert.md %}

HDBC-mssql：

{% include snippets/hdbc/insert.md %}

HRR：

{% include snippets/hrr/insert.md %}

persistent-mssql：

{% include snippets/persistent/insert.md %}

## 更新 {#updating}

mssql-simple：

{% include snippets/simple/update.md %}

HDBC-mssql：

{% include snippets/hdbc/update.md %}

HRR（`tsqlUpdate` を使います。[ガイド](hdbc-mssql#inserting-updating-and-deleting-1)を参照）：

{% include snippets/hrr/update.md %}

persistent-mssql：

{% include snippets/persistent/update.md %}

## 削除 {#deleting}

mssql-simple：

{% include snippets/simple/delete.md %}

HDBC-mssql：

{% include snippets/hdbc/delete.md %}

HRR：

{% include snippets/hrr/delete.md %}

persistent-mssql：

{% include snippets/persistent/delete.md %}

## トランザクション {#transactions}

mssql-simple：

{% include snippets/simple/transaction.md %}

HDBC-mssql（HRR も同じ）：

{% include snippets/hdbc/transaction.md %}

persistent-mssql：

{% include snippets/persistent/transaction.md %}

## エラー {#errors}

mssql-simple：

{% include snippets/simple/errors.md %}

HDBC-mssql：

{% include snippets/hdbc/errors.md %}

persistent-mssql：

{% include snippets/persistent/errors.md %}
