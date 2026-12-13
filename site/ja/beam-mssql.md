---
title: beam-mssql
parent: 日本語
nav_order: 5
---

# beam-mssql
{: .no_toc }

[beam](https://haskell-beam.github.io/beam/) のバックエンドです。
クエリを型付きの Haskell の式で書け（結合、集計、ウィンドウ関数、CTE）、`RETURNING` 付きの挿入、upsert、
beam-migrate によるマイグレーションが使えます。
[Hackage](https://hackage.haskell.org/package/beam-mssql) ·
[API リファレンス](https://hackage.haskell.org/package/beam-mssql/docs/Database-Beam-MSSQL.html) ·
[サンプルプログラム](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/beam/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

例では[サンプルのデータベース](getting-started#the-example-database)を使います。
パッケージは `beam-core`、`beam-mssql`、`mssql-simple`（接続のため）です。

{% include snippets/beam/imports.md %}

テーブルの定義には次の拡張が必要です：`DeriveAnyClass`、`DeriveGeneric`、`FlexibleContexts`、
`FlexibleInstances`、`OverloadedStrings`、`StandaloneDeriving`、`TypeFamilies`、`TypeApplications`。

## テーブルとデータベース {#tables-and-the-database}

テーブルは、フィールドが列になるレコードで、型パラメータ `f` を持ちます。
これは既存のテーブル `dbo.customers` に対応させたものです。

{% include snippets/beam/table.md %}

`SqlSerial` は `IDENTITY` 列を表します。テーブルは他のテーブルのキー（外部キー）を持てます。
`dbo.notes` は後の[マイグレーション](#migration)で作ります。

{% include snippets/beam/note-table.md %}

データベースはテーブルを並べたものです。`defaultDbSettings` はフィールド名からテーブル名と列名を決め、
`withDbModification` で別の名前にできます。

{% include snippets/beam/database.md %}

## 接続 {#connecting}

接続は mssql-simple のものです。[設定](mssql-simple#connecting)を参照してください。

{% include snippets/beam/settings.md %}

`runBeamMSSQL conn` は、モナド `MSSQLM` のアクション（beam の文）を接続の上で実行します。

{% include snippets/beam/connect.md %}

## データの読み出し {#reading-data}

`all_` はテーブルのすべての行です。`filter_`、`orderBy_`、`limit_`、`offset_` は
`WHERE`、`ORDER BY`、`TOP`、`OFFSET ... FETCH` になります。

{% include snippets/beam/select.md %}

`lookup_` は主キーで行を探します。

{% include snippets/beam/lookup.md %}

クエリはモナドで、`all_` や結合のたびにテーブルが加わります。`leftJoin_` は右側のテーブルの列を
`Maybe` として返し、`aggregate_` は行をグループにまとめます。

{% include snippets/beam/join.md %}

`runSelectReturningList` はすべての行を読み、`runSelectReturningOne` は高々 1 行を期待します。
ウィンドウ関数（`over_`、`rank_`）、`union_`、`except_`、`intersect_`、サブクエリ、`exists_`、
共通テーブル式（`selecting`、`reusing`）も使えます。

## 挿入・更新・削除 {#inserting-updating-and-deleting}

`insertExpressions` で行を挿入します。`default_` は列の値をデータベースに任せます
（`IDENTITY` の値や `DEFAULT`）。`runInsertReturningList` は挿入した行を
`OUTPUT INSERTED.*` で返します。

{% include snippets/beam/insert.md %}

{% include snippets/beam/update.md %}

{% include snippets/beam/delete.md %}

これらは `MSSQLM` のアクションで、`runBeamMSSQL` で実行します。

{% include snippets/beam/run.md %}

`insertOnConflict`（`Database.Beam.Backend.SQL.BeamExtensions`）は 1 つの `MERGE` 文になります。

{% include snippets/beam/upsert.md %}

`runUpdateReturningList` と `runDeleteReturningList` は変更した行を返します
（`OUTPUT INSERTED.*` / `OUTPUT DELETED.*`）。SQL Server の 1 文のパラメータは 2100 個までなので、
大きな挿入は分割して送ります。

## トランザクション {#transactions}

`runBeamMSSQL` はトランザクションを始めません。各文はそれぞれコミットされます。
1 つのトランザクションにするには、mssql-simple の `withTransaction` の中で実行します。

{% include snippets/beam/transaction.md %}

## マイグレーション {#migration}

beam-migrate で Haskell の定義からテーブルを作れます。

{% include snippets/beam/imports-migrate.md %}

{% include snippets/beam/migration.md %}

{% include snippets/beam/run-migration.md %}

列の型は beam-migrate のもの（`int`、`varchar`、`timestamp` など）と
`Database.Beam.MSSQL.Migrate` のもの（`nvarcharMax`、`datetime2`、`uniqueidentifier` など）です。
`Database.Beam.MSSQL.Migrate` には次のものもあります。

- `migrationBackend`：`beam-migrate` コマンドラインツール用
- `getDbConstraints`：データベースのテーブル、列、キー、インデックス、外部キーを読み、
  `autoMigrate` や `verifySchema` が Haskell の定義と比べられるようにします
- `migrateScript`：マイグレーションを `GO` 区切りの T-SQL スクリプトにします

{: .note }
`autoMigrate` はデータベース全体を定義に合わせます（データを消す変更は拒否します）。
アプリケーション専用のデータベースで使ってください。`Text` の型 `NVARCHAR(MAX)` はインデックスの
キーにできないので、インデックスを張る文字列の列には長さを指定します（`varchar (Just 100)`）。

## SQL を見る {#seeing-the-sql}

`runBeamMSSQLDebug` は各文をパラメータと一緒に表示します。

{% include snippets/beam/debug.md %}

```
SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[email] AS [res2], [t0].[created_at] AS [res3] FROM [customers] AS [t0] WHERE ([t0].[id]) = (@p1)
-- With values: [("@p1",ParamValue TIIntN4 (Just "\STX\NUL\NUL\NUL"))]
```

値は SQL の文字列には埋め込まず、パラメータ（`@p1` など）として送ります。

## 型 {#types}

| Haskell | SQL Server（beam-migrate が作る型） |
|---|---|
| `Int16`、`Int32`、`Int64` | `SMALLINT`、`INT`、`BIGINT` |
| `SqlSerial Int32`、`SqlSerial Int64` | `INT IDENTITY(1,1)`、`BIGINT IDENTITY(1,1)` |
| `Word8` | `TINYINT` |
| `Double`、`Float` | `FLOAT`、`REAL` |
| `Scientific` | `NUMERIC(20, 10)`（どの `decimal` / `numeric` も読めます） |
| `Bool` | `BIT` |
| `Text` | `NVARCHAR(MAX)` |
| `ByteString` | `VARBINARY(MAX)` |
| `Day`、`TimeOfDay` | `DATE`、`TIME(7)` |
| `LocalTime`、`UTCTime` | `DATETIME2(7)` |
| `ZonedTime` | `DATETIMEOFFSET(7)` |
| `UUID` | `UNIQUEIDENTIFIER` |

## beam の SQL の書き方 {#how-beams-sql-is-written}

T-SQL は beam の SQL と次の点で異なります。

- `limit_` は `TOP (n)`、`orderBy_` があれば `OFFSET ... FETCH` になります。
  `nullsFirst_` / `nullsLast_` は `CASE WHEN x IS NULL` のキーを加えます。
- T-SQL には真偽値がないので、値として使う条件は `CASE WHEN ... THEN 1 ELSE 0 END` になります。
  `charLength_` は末尾の空白を数えない `LEN` です。
- `insertOnConflict` は `MERGE ... WITH (HOLDLOCK)` で、衝突する列の指定が必要です
  （`anyConflict` は使えません）。
- `filterWhere_`、`nthValue_`、回帰の集計関数、`similarTo_`、`intersectAll_` / `exceptAll_`、
  配列は使えません。
- `position_`（beam-core 0.11.1）と、2 つのサブクエリの `outerJoin_` は beam 自体の不具合で、
  どのバックエンドでも正しく動きません。

## さらに {#more}

- [README](https://github.com/mitsuji/beam-mssql#readme)：各構文がどの SQL になるか、型、
  beam-migrate、制限の詳細
- [beam のユーザーガイド](https://haskell-beam.github.io/beam/)
