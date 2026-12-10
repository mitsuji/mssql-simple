---
title: HDBC-mssql と HRR
parent: 日本語
nav_order: 3
---

# HDBC-mssql と HRR
{: .no_toc }

[HDBC](https://hackage.haskell.org/package/HDBC) のドライバです。`?` のパラメータを使って
SQL を書き、値は `SqlValue` で受け渡します。その上で
[HRR (relational-record)](https://hackage.haskell.org/package/relational-query-HDBC)
を使うと、型付きのクエリを書けます。
[Hackage](https://hackage.haskell.org/package/HDBC-mssql) ·
[API リファレンス](https://hackage.haskell.org/package/HDBC-mssql/docs/Database-HDBC-MSSQL.html) ·
サンプルプログラム：[HDBC](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/hdbc/Main.hs)、
[HRR](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/hrr/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

例では[サンプルのデータベース](getting-started#the-example-database)と
`OverloadedStrings` を使います。パッケージは `HDBC` と `HDBC-mssql` です。

{% include snippets/hdbc/imports.md %}

## 接続 {#connecting}

`ConnectSettings` は mssql-simple のもので、`Database.HDBC.MSSQL` から再エクスポートされています。
フィールドは [mssql-simple のページ](mssql-simple#connecting)を見てください。

{% include snippets/hdbc/settings.md %}

`connectMSSQL` で接続し、`disconnect` で切断します。

{% include snippets/hdbc/connect.md %}

{: .important_ja }
HDBC-mssql の接続は自動コミット**ではありません**。`SELECT` も含めてすべての文はトランザクションの中で実行され、
トランザクションは `commit` か `rollback` まで続きます。開いたままのトランザクションはロックを持ち続けるので、
読むだけのときも commit してください。`disconnect` はコミットしていない変更をロールバックします。
もう一つのモードは[自動コミット](#autocommit)を見てください。

ADO.NET や ODBC の接続文字列を使うなら `connectMSSQLString` です。

```haskell
conn <- connectMSSQLString
  "Server=tcp:localhost,1433;Database=example;User Id=sa;Password=...;TrustServerCertificate=True"
```

## データの参照 {#reading-data}

`quickQuery'` は文を実行し、すべての行を `SqlValue` のリストで返します。パラメータは SQL の中で `?`
と書き、`toSql` で順に渡します。`fromSql` で値を Haskell の型に変換します。

{% include snippets/hdbc/record.md %}

{% include snippets/hdbc/select.md %}

{% include snippets/hdbc/select-one.md %}

列の値：

| SQL Server | `SqlValue` | `fromSql` の変換先 |
|---|---|---|
| `int`、`smallint`、`tinyint` / `bigint` | `SqlInt32` / `SqlInt64` | `Int`、`Int32`、`Int64`、`Integer` |
| `bit` | `SqlBool` | `Bool` |
| `decimal`、`numeric`、`money` | `SqlRational` | `Rational`、`Double` |
| `float`、`real` | `SqlDouble` | `Double` |
| `nvarchar`、`varchar` など | `SqlString` | `Text`、`String` |
| `varbinary`、`binary` | `SqlByteString` | `ByteString` |
| `date`、`time` | `SqlLocalDate`、`SqlLocalTimeOfDay` | `Day`、`TimeOfDay` |
| `datetime2`、`datetime` | `SqlLocalTime` | `LocalTime` |
| `datetimeoffset` | `SqlZonedTime` | `ZonedTime`、`UTCTime` |
| `uniqueidentifier` | `SqlString` | `String` |
| `NULL` | `SqlNull` | `Maybe a`（`Nothing`） |

### 大きな結果 {#large-results}

文の行は、取り出すときにサーバーから読まれます。準備した文（prepare）なら、`fetchRow` で 1 行ずつ取り出せます。

{% include snippets/hdbc/stream.md %}

`quickQuery`（`'` なし）と `fetchAllRows` は行を遅延して返します。

## 追加・更新・削除 {#inserting-updating-and-deleting}

`run` は文を実行し、影響を受けた行数を返します。`IDENTITY` 列の値を得るには
`OUTPUT INSERTED.id` を付けて行として読みます。

{% include snippets/hdbc/insert.md %}

{% include snippets/hdbc/update.md %}

{% include snippets/hdbc/delete.md %}

`commit` を忘れずに。`INSERT` に `OUTPUT` 句を付けられないとき（ライブラリが作る文など）は、
`optLastInsertId` を付けて接続します。

{% include snippets/hdbc/last-insert-id.md %}

## トランザクション {#transactions}

接続は常にトランザクションの中にあり、`commit` で終わります。HDBC の `withTransaction`
は、処理が終わるとコミットし、例外が投げられるとロールバックします。

{% include snippets/hdbc/transaction.md %}

### 自動コミット {#autocommit}

`optAutoCommit` を付けると、文は終わるたびにコミットされます。`inTransaction`
は複数の文を一つのトランザクションで実行します（`beginTransaction` は `commit` か `rollback` まで続くトランザクションを始めます）。

{% include snippets/hdbc/autocommit.md %}

## エラー {#errors}

{% include snippets/hdbc/errors.md %}

SQL Server には SQLSTATE がないので、`seNativeError` がエラー番号、`seErrorMsg` がメッセージです。
コマンドのタイムアウト（`csCommandTimeout`）は `seNativeError` が -2 の `SqlError` になり、接続はそのまま使えます。

## HRR {#hrr}

[HRR](https://khibino.github.io/haskell-relational-record/) はクエリを型付きの Haskell
の値として書きます。列の名前と型はコンパイル時に検査されます。
[relational-query-HDBC](https://hackage.haskell.org/package/relational-query-HDBC) と
[relational-schemas](https://hackage.haskell.org/package/relational-schemas) の SQL Server
用の設定で、HDBC-mssql の上で動きます。

```
build-depends: HDBC, HDBC-mssql, relational-query, relational-query-HDBC, relational-schemas
```

{% include snippets/hrr/imports.md %}

### テーブル {#the-table}

`defineTableDefault` はテーブルのレコード型と列のセレクタを作ります。Template Haskell
なので、別のモジュールに置きます。

{% include snippets/hrr/table.md %}

{: .note_ja }
`defineTableFromDB` はコンパイル時にデータベースから列を読みます。HDBC-mssql
でも使えますが、ビルドにサーバーが必要になります。

### 接続 {#connecting-1}

接続は HDBC と同じです。HRR の `INSERT` には `OUTPUT` 句がないので、生成された id を得るために
`optLastInsertId` を付けます。

{% include snippets/hrr/connect.md %}

### データの参照 {#reading-data-1}

`Relation p r` は、パラメータ `p`（プレースホルダ）を取り `r` の行を返すクエリです。`runQuery'` で実行します。

{% include snippets/hrr/select-one.md %}

{% include snippets/hrr/select.md %}

`><` で列の組を作り、一部の列だけを選べます。

{% include snippets/hrr/project.md %}

### 追加・更新・削除 {#inserting-updating-and-deleting-1}

`insert` に値を渡す列を指定します（ここでは `name` と `email`。`id` と `created_at` はテーブルが作ります）。

{% include snippets/hrr/insert.md %}

{: .important_ja }
HRR は `UPDATE dbo.customers T0 SET ...` や `DELETE FROM dbo.customers T0 ...`
という文を作りますが、SQL Server はこれを受け付けません（対象テーブルの別名は `FROM`
で宣言する必要があります）。HRR が対応するまでは、次の二つの関数で書き換えてください。

{% include snippets/hrr/tsql.md %}

{% include snippets/hrr/update.md %}

{% include snippets/hrr/delete.md %}

`runInsert`、`runUpdate`、`runDelete` で実行すると行数が返ります。HDBC と同じように commit します。

{% include snippets/hrr/run.md %}

`runKeyUpdate conn (primaryUpdate tableOfCustomers) customer` は主キーで行全体を更新します（この形はそのまま受け付けられます）。

{: .note_ja }
SQL Server で知っておくとよいことがほかにもあります。クエリの中の文字列リテラル（`value "..."`）は
`N'...'` にならないので、ASCII 以外の文字列はプレースホルダで渡してください。HRR
にはロックヒント（`UPDLOCK`）がありません。

## その他 {#more}

- 出力パラメータ付きのストアドプロシージャや表値パラメータ：`withRawConnection`
  で同じセッションの mssql-simple の接続を使えます
- `getTables`、`describeTable`
- 動作の詳細（ストリーミング、`varchar` のコードページ、`SqlNull`）は
  [README](https://github.com/mitsuji/HDBC-mssql#readme) にあります
