---
title: persistent-mssql
parent: 日本語
nav_order: 4
---

# persistent-mssql
{: .no_toc }

[persistent](https://hackage.haskell.org/package/persistent) のバックエンドです。
Yesod や Servant のアプリケーションで使われる、エンティティ、型付きのフィルタ、マイグレーション、接続プールが使えます。
[Hackage](https://hackage.haskell.org/package/persistent-mssql) ·
[API リファレンス](https://hackage.haskell.org/package/persistent-mssql/docs/Database-Persist-MSSQL.html) ·
[サンプルプログラム](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/persistent/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

例では[サンプルのデータベース](getting-started#the-example-database)を使います。
パッケージは `persistent`、`persistent-mssql`、`monad-logger` です。

{% include snippets/persistent/imports.md %}

エンティティの定義には次の拡張が必要です：`DataKinds`、`DerivingStrategies`、`FlexibleInstances`、
`GADTs`、`GeneralizedNewtypeDeriving`、`MultiParamTypeClasses`、`OverloadedStrings`、
`QuasiQuotes`、`StandaloneDeriving`、`TemplateHaskell`、`TypeFamilies`、`TypeOperators`、
`UndecidableInstances`。

## エンティティ {#entities}

エンティティがテーブルに対応します。これは既存のテーブル `dbo.customers` に対応させたものです。

{% include snippets/persistent/entity.md %}

レコード `Customer`、キーの型 `CustomerId`（`id` 列）、フィルタや更新に使うフィールド名
（`CustomerName`、`CustomerEmail`）が作られます。

## 接続 {#connecting}

`ConnectSettings` は mssql-simple のもので、`Database.Persist.MSSQL` から再エクスポートされています。
フィールドは [mssql-simple のページ](mssql-simple#connecting)を見てください。

{% include snippets/persistent/settings.md %}

`withMSSQLPool settings size` で接続プールを開き、`runSqlPool` でその接続の一つを使って persistent の処理を実行します。

{% include snippets/persistent/connect.md %}

`withMSSQLPool` はロガーのあるモナド（`MonadLoggerIO`）で動きます。`runNoLoggingT`
を使うか、SQL を見たいときは `runStdoutLoggingT` を使います。`withMSSQLConn`
は接続を一つだけ開きます（`runSqlConn`）。Web アプリケーションでは、`createMSSQLPool`
でプールを一度だけ作って持っておきます。

## データの参照 {#reading-data}

{% include snippets/persistent/select-one.md %}

{% include snippets/persistent/select.md %}

`selectList` は `Entity Customer` を返します。`entityKey` がキー、`entityVal` がレコードです。
`selectFirst`、`count`、`exists`、`selectSource`（行をストリームで受け取る）も同じフィルタを取ります。

## 追加・更新・削除 {#inserting-updating-and-deleting}

`insert` はデータベースが作ったキー（`IDENTITY` の値）を返します。

{% include snippets/persistent/insert.md %}

{% include snippets/persistent/update.md %}

{% include snippets/persistent/update-where.md %}

{% include snippets/persistent/delete.md %}

これらは `SqlPersistT` の処理なので、`runSqlPool` で実行します。

{% include snippets/persistent/run.md %}

`fromSqlKey` はキーを `Int64` に、`toSqlKey` はその逆に変換します。

`upsert`、`putMany`、`repsertMany` は SQL Server の `MERGE` 文一つで実行されます。

## トランザクション {#transactions}

`runSqlPool`（または `runSqlConn`）一回が一つのトランザクションです。処理が終わるとコミットされ、例外が投げられるとロールバックされます。

{% include snippets/persistent/transaction.md %}

`transactionSave` は処理の途中でコミットし、`transactionUndo` はロールバックします。
`runSqlPoolWithIsolation` は分離レベルを取ります。

## 生の SQL {#raw-sql}

フィルタで書けないこと（`LIKE`、結合、`OUTPUT`）は `rawSql` で書けます。エンティティや `Single a` の組として読めます。

{% include snippets/persistent/raw.md %}

行を返さない文は `rawExecute` で実行します。パラメータは `?` で、値は `PersistValue` です。

## マイグレーション {#migration}

`mkMigrate` はエンティティのマイグレーションを作り、`runMigration` はそのテーブルを作成・変更します。

{% include snippets/persistent/migration-entity.md %}

{% include snippets/persistent/migration.md %}

最初の実行でテーブルが作られます。

```
Migrating: CREATe TABLE [notes] ([id] BIGINT IDENTITY(1,1) NOT NULL PRIMARY KEY, [customer] BIGINT NOT NULL, [body] NVARCHAR(MAX) NOT NULL)
```

{: .note_ja }
テーブルはユーザーの既定のスキーマに作られます。キーは `BIGINT IDENTITY(1,1)`、`Text` は
`NVARCHAR(MAX)`（`maxlen=n` で `NVARCHAR(n)`）、`UTCTime` は UTC の `DATETIME2(7)` です。
上の `Customer` のように、マイグレーションを使わずに既存のテーブルに対応させることもできます。

## エラー {#errors}

{% include snippets/persistent/errors.md %}

`SqlError`（mssql-simple の `Database.MSSQLServer.Query`）には、エラーの番号、メッセージ、その他の詳細が入っています。

## その他 {#more}

- [README](https://github.com/mitsuji/persistent-mssql#readme)：型、upsert、ストリーミング、マイグレーションの詳細
- [persistent のドキュメント](https://www.yesodweb.com/book/persistent)
