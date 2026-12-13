---
title: mssql-simple
parent: 日本語
nav_order: 2
---

# mssql-simple
{: .no_toc }

名前付きパラメータの SQL、行からタプルやレコードへの変換、ストアドプロシージャ、
表値パラメータ、ストリーミング。
[Hackage](https://hackage.haskell.org/package/mssql-simple) ·
[API リファレンス](https://hackage.haskell.org/package/mssql-simple/docs/Database-MSSQLServer-Query.html) ·
[サンプルプログラム](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/simple/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

コード例は [サンプルのデータベース](getting-started#the-example-database) を使い、
`OverloadedStrings`（レコードには `DeriveGeneric` と `DeriveAnyClass` も）が必要です。
必要なものは 2 つのモジュールにそろっています。

{% include snippets/simple/imports.md %}

## 接続 {#connecting}

接続先は `ConnectSettings` で表します。`defaultConnectSettings` から必要なところを変えます。

{% include snippets/simple/settings.md %}

`connectWith` で接続し、`close` で閉じます。例外が起きても閉じられるように
`bracket` を使います。

{% include snippets/simple/connect.md %}

よく使う設定です。

| フィールド | 既定値 | |
|---|---|---|
| `csHost`、`csPort` | `""`、`1433` | サーバ。名前付きインスタンスなら、そのポート |
| `csDatabase` | `""` | データベース（`""` ならログインの既定のデータベース） |
| `csAuthentication` | | `SqlPassword user password`、または Entra ID のトークン（`AccessToken`。[Microsoft Entra ID](entra) を参照） |
| `csEncrypt` | `EncryptMandatory` | セッション全体を TLS 1.2 で暗号化します。`EncryptStrict` は TDS 8.0（最初に TLS、TLS 1.3 も可。SQL Server 2022、Azure SQL） |
| `csTrustServerCertificate` | `False` | `True` にするとサーバ証明書を検証しません。自己署名証明書の開発用サーバだけで使います |
| `csCAFile` | `Nothing` | 追加で信頼する CA 証明書の PEM ファイル（社内 CA など） |
| `csHostNameInCertificate` | `Nothing` | `csHost` が IP アドレスや別名のとき、証明書にあるはずの名前 |
| `csConnectTimeout` | `Just 15` | ログインを待つ秒数 |
| `csCommandTimeout` | `Nothing` | 各要求を待つ秒数。時間切れになると要求を中断し、`ResponseTimeout` を投げます |
| `csApplicationName` | `""` | `sys.dm_exec_sessions` に表示される名前 |
| `csConnectRetryCount` | `2` | 一時的なエラー（Azure SQL のフェイルオーバーや流量制限）でログインを再試行する回数 |

{: .important_ja }
本番では `csTrustServerCertificate = False` のままにしてください。証明書は、
システムが信頼する CA と `csHost` で検証されます。社内 CA の証明書を使うサーバなら、
その CA を `csCAFile` に指定します。

`Connection` は複数のスレッドから使えます（要求は順番に処理されます）。
Web アプリでは、たいてい [resource-pool](https://hackage.haskell.org/package/resource-pool)
などで接続をプールします。
[Sharing connections](https://github.com/mitsuji/mssql-simple#sharing-connections) を参照してください。

## データを読む {#reading-data}

`query` はパラメータ付きの文を実行し、各行を変換します。行はタプル、`Only a`（1 列）、
または `FromRow` を導出したレコードに変換できます。

{% include snippets/simple/record.md %}

パラメータは SQL の中で `@name` と書き、`"@name" =: value` で渡します。
値は SQL とは別に送られる（`sp_executesql`）ので、SQL インジェクションは起きず、
サーバは実行計画を再利用できます。

{% include snippets/simple/select-one.md %}

{% include snippets/simple/select.md %}

列の型と Haskell の型：

| SQL Server | Haskell |
|---|---|
| `int`、`bigint`、`smallint`、`tinyint` | `Int`、`Int64`、`Int32`、`Int16`、`Word8`、`Integer` |
| `bit` | `Bool` |
| `decimal(p,s)`、`numeric(p,s)` | `Fixed`（小数 2 桁なら `Fixed E2` など） |
| `money`、`smallmoney` | `Money` |
| `float`、`real` | `Double`、`Float` |
| `nvarchar`、`nchar`、`ntext`、`varchar`、`char`、`text` | `Text`、遅延 `Text`、`String`（`varchar` は照合順序のコードページで読みます） |
| `varbinary`、`binary`、`image` | `ByteString`（正格・遅延） |
| `date`、`time` | `Day`、`TimeOfDay` |
| `datetime2`、`datetime`、`smalldatetime` | `LocalTime`、`UTCTime` |
| `datetimeoffset` | `ZonedTime`、`UTCTime` |
| `uniqueidentifier` | `UUID` |
| NULL になりうる列 | `Maybe a` |

`Maybe` でない型に `NULL` を読もうとすると、`ConversionError`（列と型の情報つき）が投げられます。

### 列名で読む {#columns-by-name}

レコードは、既定では列の位置で対応します。`genericFromRowByName` を使うと、
フィールド名と同じ名前の列に対応します（順番は自由、大文字小文字は区別しません）。

{% include snippets/simple/by-name.md %}

`FromRow` のインスタンスを手で書くときは、`fieldNamed "email"` で 1 列を名前で、
`field` で次の列を位置で読みます。両方を混ぜて使えます。

### 大きな結果 {#large-results}

`query` は結果全体をメモリに読み込みます。`fold` は届いた行から順に処理します。

{% include snippets/simple/fold.md %}

## 追加・更新・削除 {#inserting-updating-and-deleting}

`execute` は文を実行し、影響した行数を返します。`IDENTITY` 列の値を得るには、
`OUTPUT INSERTED.id` を付けて `query` で実行します。

{% include snippets/simple/insert.md %}

{% include snippets/simple/update.md %}

{% include snippets/simple/delete.md %}

パラメータのない版として `query_` と `execute_` があります。

## トランザクション {#transactions}

{% include snippets/simple/transaction.md %}

`withTransactionLevel Serializable conn action` は、分離レベル
（`ReadCommitted`、`RepeatableRead`、`Snapshot` など）を指定して実行します。
トランザクションの外では、文ごとに確定します。

## ストアドプロシージャ {#stored-procedures}

例で使うプロシージャは、サンプルプログラムが実行する
[procedures.sql](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/simple/procedures.sql)
で作っています。

{% include snippets/simple/procedures-sql.md %}

### 出力パラメータと戻り値 {#output-parameters-and-the-return-status}

{% include snippets/simple/proc-output.md %}

既定値のあるパラメータ（ここでは `@email`）は省略できます。`outputValue` は、その名前の出力パラメータがないときや、
値がその型に変換できないときに `ConversionError` を投げます。

### 結果セット {#result-sets}

{% include snippets/simple/proc-results.md %}

関数が読まなかった結果セットは読み飛ばされます（`callProc_` は一つも読みません）。出力パラメータは
`callProc` の結果の 2 番目の要素です。

### 表値パラメータ {#table-valued-parameters}

{% include snippets/simple/proc-tvp.md %}

`tvp` は文のパラメータにも使えます（`query conn "SELECT ... JOIN @ids ..." ["@ids" =: tvp "dbo.id_list" rows]`）。
行は `deriving (Generic, ToRow)` したレコードでもよく、そのフィールドが順にテーブル型の列になります。

## バルクロード {#bulk-load}

`bulkInsert` は、バルクロードのプロトコル（`INSERT BULK`。`bcp` や
`SqlBulkCopy` と同じ）で多くの行を 1 回のリクエストで挿入します。数千行以上
なら INSERT 文よりずっと速くなります。

{% include snippets/simple/bulk.md %}

- 行は `tvp` と同じく、タプル、`Only`、`deriving (Generic, ToRow)` のレコード
  です。フィールドが、名前を挙げた列に順に入ります。それ以外の列は既定値
  （`IDENTITY` 列は次の値）になります。
- サーバーは列の型そのままの値を求めるので、先にテーブルから列の型を読み、
  値を変換します。`Int` は `tinyint` 〜 `bigint`、`decimal`、`float` に、
  `Text` は `nvarchar` に、または列のコードページで `varchar` に、
  `LocalTime` は `datetime2` や `datetime` に、などです。入らない値（範囲外、
  長すぎる、コードページにない文字、NOT NULL の列への NULL）は `BulkError`
  になり、何も送られません。
- `bcp` と同じく、CHECK 制約と外部キーは検査されず、トリガーも動きません。
  必要ならオプションで指定します。

```haskell
bulkInsertWith defaultBulkOptions { bulkCheckConstraints = True, bulkFireTriggers = True, bulkTabLock = True }
  conn "dbo.customers" ["name", "email"] rows
```

- 1 回の呼び出しが 1 つの文です。失敗するとまとめてロールバックされ、
  `withTransaction` のトランザクションにも含まれます。行は送る前にすべて
  エンコードするので、とても大きなデータは分けて（たとえば 1 万行ずつ）
  入れてください。

## エラー {#errors}

{% include snippets/simple/errors.md %}

`SqlError` には、エラーの番号、重大度、メッセージ、プロシージャ、行番号が入っています
（`sqlErrorAll` に、その要求のすべてのエラー）。`csCommandTimeout`、
`System.Timeout.timeout` などの非同期例外で中断した要求はサーバ側で取り消され、
接続はそのまま使えます。

## その他 {#more}

- 文の複数の結果セット：`queryMultiple`、`nextResult`
- 文の出力パラメータ：`executeWithOutputs`
- プール、タイムアウト、メッセージ、再試行、証明書：[応用的なトピック](advanced)
- `PRINT` のメッセージ：`setMessageHandler`

[README](https://github.com/mitsuji/mssql-simple#queries) と
[API リファレンス](https://hackage.haskell.org/package/mssql-simple/docs/Database-MSSQLServer-Query.html)
も見てください。
