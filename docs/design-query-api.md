# 新しいクエリ API 設計案（M2）

状態: 確定（2026-12-04）。論点 1〜6 は案どおり。`queryMultiple` を追加。

## 方針

- **既存 API は変えない。** `sql`、`rpc`、`RpcQuery`、`Row`、`QueryError` はそのまま残し、新しい関数と型を追加します。
- **型のずれと冗長さを解消する。** パラメータ付きクエリを型安全かつ短く書けるようにします。今の書き方では次の 2 点が問題です。
  - `sp_executesql` の宣言文字列（`"@n int"`）を手で書く必要があり、値の型との対応がずれやすい。
  - タプルの位置で型を合わせる必要があり、記述が冗長になる。
- **TDS 7.3 以降が前提。** `connectWith` で作った接続（既定で TDS 7.4）を対象にします。date や datetime2 のパラメータは TDS 7.3 以降でしか送れないためです。旧 `connect`（TDS 7.1）でも、それらの型を使わなければ動きます。
- **お手本は postgresql-simple と Dapper。** Haskell 利用者が慣れた形にします。

## 1. 使い方のイメージ

```haskell
{-# LANGUAGE OverloadedStrings, DeriveGeneric, DeriveAnyClass #-}
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

data Customer = Customer
  { customerId   :: Int
  , customerName :: Text
  , email        :: Maybe Text
  , createdAt    :: UTCTime
  } deriving (Show, Generic, FromRow)

findCustomers :: Connection -> Text -> IO [Customer]
findCustomers conn prefix =
  query conn "SELECT id, name, email, created_at FROM customers WHERE name LIKE @p + '%'"
    ["@p" =: prefix]

rename :: Connection -> Int -> Text -> IO Int64
rename conn i name =
  execute conn "UPDATE customers SET name = @name WHERE id = @id"
    ["@id" =: i, "@name" =: name]          -- 戻り値は影響を受けた行数

countAll :: Connection -> IO Int
countAll conn = do
  [Only n] <- query_ conn "SELECT COUNT(*) FROM customers"
  return n
```

同じことを今の API で書くと、次のようになります。

```haskell
rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT ... WHERE name LIKE @p + '%'")
                                 , nvarcharVal "" (Just "@p nvarchar(4000)")
                                 , nvarcharVal "@p" (Just prefix) ))
-- 結果は RpcResponse ... の形で受け取り、パターンマッチで取り出す
```

## 2. 関数

| 関数 | 型 | 内容 |
|---|---|---|
| `query` | `FromRow r => Connection -> Text -> [Param] -> IO [r]` | パラメータ付きで実行し、最初の結果セットの行を返す |
| `query_` | `FromRow r => Connection -> Text -> IO [r]` | パラメータなし（SQL バッチとして送る） |
| `execute` | `Connection -> Text -> [Param] -> IO Int64` | 行を返さない文を実行し、影響を受けた行数を返す |
| `execute_` | `Connection -> Text -> IO Int64` | パラメータなし |
| `fold` | `FromRow r => Connection -> Text -> [Param] -> a -> (a -> r -> IO a) -> IO a` | 行を届いた順に処理する（ストリーミング） |
| `fold_` | パラメータなし版 | |
| `queryMultiple` | `Connection -> Text -> [Param] -> (Results -> IO a) -> IO a` | 複数の結果セットを順に読む（Dapper の `QueryMultiple` 相当） |
| `nextResult` | `FromRow r => Results -> IO [r]` | 次の結果セットを読む。残っていなければ例外 |
| `foldResult` | `FromRow r => Results -> a -> (a -> r -> IO a) -> IO a` | 次の結果セットを行ごとに処理する |

**決めたこと**

- **送り方：** パラメータがあれば `sp_executesql` の RPC として送ります。宣言文字列（`@id bigint, @name nvarchar(4000)`）はパラメータの型から自動で作ります。パラメータがなければ SQL バッチとして送ります。
- **`query` が返す結果セット：** 最初の 1 つだけを返します。後続の結果セットは読み捨てます（Dapper の `Query` と同じ）。複数の結果セットが必要なときは `queryMultiple` を使います。
- **`queryMultiple`：** 結果セットごとに違う型で受け取れます。応答を読みながら取り出すので、すべての結果セットを一度にメモリに置きません。ブロックを抜けた時点で残りは読み捨てます。
- **`execute` の行数：** 最後の文の行数ではなく、DONE トークンの行数の合計を返します（ODBC の `SQLRowCount` に近い挙動）。
- **エラー：** 新しい関数は `SqlError` を投げます（§5）。

## 3. パラメータ（`Param`、`=:`、`ToParam`）

```haskell
data Param                                  -- 名前・SQL の型・値（抽象型）
(=:) :: ToParam a => Text -> a -> Param     -- "@id" =: (42 :: Int)

class ToParam a where
  toParam :: a -> ParamValue                -- SQL の型と値
```

Haskell の型と SQL の型は、次のように対応させます。

| Haskell の型 | SQL の型 |
|---|---|
| `Int`、`Int64` | `bigint` |
| `Int32` | `int` |
| `Int16` | `smallint` |
| `Word8` | `tinyint` |
| `Bool` | `bit` |
| `Double` | `float` |
| `Float` | `real` |
| `Text` | 4000 文字以内なら `nvarchar(4000)`、それより長ければ `nvarchar(max)` |
| `ByteString` | 8000 バイト以内なら `varbinary(8000)`、それより長ければ `varbinary(max)` |
| `Day` | `date` |
| `TimeOfDay` | `time(7)` |
| `LocalTime` | `datetime2(7)` |
| `UTCTime` | `datetime2(7)`（UTC の値として送る） |
| `ZonedTime` | `datetimeoffset(7)` |
| `Fixed E2`、`Fixed E4` など | `decimal(38, s)` |
| `Money` | `money` |
| `UUID` | `uniqueidentifier` |
| `Maybe a` | `a` と同じ型で、`Nothing` は NULL |

**決めたこと**

- **文字列の長さ：** 長さに応じて 4000 と `max` の 2 段にしています。値ごとに `nvarchar(5)` や `nvarchar(7)` と宣言すると、宣言の違うクエリが別々にプランキャッシュされ、キャッシュが膨らむためです。SqlClient も同じ方法を取っています。
- **`Int`：** Haskell の `Int` は 64 ビットなので、`bigint` として送ります。`int` の列と比べても、SQL Server が暗黙に変換するので結果は変わりません。
- **`String` の扱い：** `String` を `nvarchar` として送ることにしてよいか、確認させてください（論点 3）。
- **型を自分で決めたいとき：** `"@code" =: Varchar "ABC"` のような newtype で指定できます。この newtype は `Varchar`、`Char`、`NChar`、`Decimal p s` を用意します。

## 4. 結果の行（`FromRow`、`FromField`）

```haskell
class FromRow a where
  fromRow :: RowParser a
  default fromRow :: (Generic a, GFromRow (Rep a)) => RowParser a   -- レコード型は deriving で済む

field :: FromField a => RowParser a          -- 次の列を読む
```

- **`FromField`：** 既存の `Data` クラスを再利用します。新しい型クラスは作らないので、`Data` のインスタンスを持つ型はすべてそのまま使えます。
- **インスタンス：** `Only a` とタプル（2〜30 要素）は、既存の `Row` と同じく Template Haskell で用意します。レコード型は `deriving (Generic, FromRow)` だけで使えます。手で書く場合は次のようにします。
  ```haskell
  instance FromRow Customer where
    fromRow = Customer <$> field <*> field <*> field <*> field
  ```
- **対応づけ：** 列は名前ではなく位置で対応させます（postgresql-simple と同じ）。名前で取り出す `fieldNamed "email"` は、要望があれば後で追加します。
- **変換に失敗したとき：** `ConversionError` を投げます。今の `Row` は `error` で落ちますが、新しい API では例外の型と中身で原因が分かるようにします。
  - 中身：列の位置、列名、SQL の型、Haskell の型、理由
  - 理由の例：NULL を `Maybe` でない型で受けた、型が合わない、列の数が合わない
- **既存の `Row` との関係：** 別々のクラスにします。両方にインスタンスを持つ型（タプルなど）は、どちらの API でも使えます。

## 5. エラーとメッセージ

```haskell
data SqlError = SqlError
  { sqlErrorNumber    :: Int        -- 例: 2627（一意制約違反）
  , sqlErrorState     :: Int
  , sqlErrorSeverity  :: Int        -- class
  , sqlErrorMessage   :: Text
  , sqlErrorServer    :: Text
  , sqlErrorProcedure :: Text
  , sqlErrorLine      :: Int
  , sqlErrorAll       :: [Info]     -- 1 つの要求で返ったすべての ERROR（先頭が上の各フィールド）
  } deriving Show
instance Exception SqlError
```

- **投げる例外：** 新しい関数はすべて `SqlError` を投げます。既存の `sql` と `rpc` はこれまでどおり `QueryError` を投げます。
- **メッセージの受け取り：** INFO トークン（`PRINT` や、重大度 10 以下の `RAISERROR`）は、接続ごとのハンドラーで受け取れるようにします。
  - `connectWith` の設定に `csOnMessage :: Info -> IO ()` を追加します。既定では何もしません。
  - 旧 `connect` の接続にも使えるよう、`setMessageHandler :: Connection -> (Info -> IO ()) -> IO ()` を用意します。
  - ハンドラーは、要求を出したスレッドで呼びます。

## 6. トランザクション

```haskell
data IsolationLevel = ReadUncommitted | ReadCommitted | RepeatableRead | Serializable | Snapshot

withTransactionLevel :: IsolationLevel -> Connection -> IO a -> IO a
```

- **流れ：** `SET TRANSACTION ISOLATION LEVEL ...; BEGIN TRANSACTION` で始め、終わったら（コミットでもロールバックでも）`SET TRANSACTION ISOLATION LEVEL READ COMMITTED` で既定に戻します。
- **既定に戻す理由：** 分離レベルはセッションに残るので、戻さないとプールで次にその接続を使う処理に引き継がれてしまうためです。
- **既存の関数：** `withTransaction` は変えません。

## 7. 追加: 出力パラメータと TVP（2026-12-04）

```haskell
callProc           :: Connection -> Text -> [Param] -> (Results -> IO a) -> IO (a, Outputs)
callProc_          :: Connection -> Text -> [Param] -> IO Outputs
executeWithOutputs :: Connection -> Text -> [Param] -> IO (Int64, Outputs)
output             :: ToParam a => Text -> a -> Param         -- 初期値つきの出力パラメータ
outputValue        :: FromField a => Outputs -> Text -> IO a  -- 名前は @ の有無・大文字小文字を問わない
returnStatus       :: Outputs -> Maybe Int

tvp   :: ToRow r => Text -> [r] -> Table    -- "@ids" =: tvp "dbo.IdList" rows
class ToRow a                               -- タプル、Only、deriving (Generic, ToRow)
```

- **ストアドプロシージャ：** `callProc` は名前で RPC を送ります（`sp_executesql` を経由しない）。結果セットは `queryMultiple` と同じく `nextResult` / `foldResult` で読みます。
- **出力パラメータの型：** 初期値の型から決まります（`Int32` なら `int`）。`Text` は初期値が 4000 文字以内なら `nvarchar(4000)` なので、それより長い値を返すパラメータには長い初期値を渡すか `nvarchar(max)` 用の型を今後追加します。
- **`sp_executesql` の出力パラメータ：** `executeWithOutputs` で読めます（宣言に `OUTPUT` を付けます）。
- **TVP の列の型：** Haskell の型から決まります。文字列・バイナリの列は、どれかの行の値が長ければ `(max)` にします。空の表も送れます。
- **型名：** `dbo.IdList`、`[dbo].[IdList]`、`IdList` を受け付けます。プロシージャを呼ぶときは空でもよく、その場合サーバーがパラメータの型を使います。`sp_executesql` では必須です（宣言に `READONLY` を付けます）。

## 8. 今回は入れないもの

Bulk Copy、名前による列の取り出し、`varchar` 列の `Text` 変換（照合順序に応じたもの）は今回入れません。いずれも、必要になった時点で別の作業として扱います。

## 9. 確認していただきたい論点（確定済み）

1. **関数名：** postgresql-simple に合わせて `query`、`execute`、`fold` にする案です。既存の `sql`、`rpc` とは衝突しません。ただし、利用者のコードと名前がぶつかる可能性はあります。別名（`sqlQuery` など）にするか、別モジュール（`Database.MSSQLServer.Simple` など）に分ける手もあります。
2. **置き場所：** `Database.MSSQLServer.Query` から一緒に公開する案です。上の 1 で別モジュールにするなら、そちらに置きます。
3. **`String` パラメータ：** `ToParam String` を用意して `nvarchar` として送ってよいか。用意しないと `Text` への変換を強制することになります。
4. **`Int` を `bigint` にする件：** 問題ないか。
5. **`query` の結果セット：** 最初の 1 つだけを返し、後続は読み捨てる案です。後続の結果セットがあればエラーにする方が安全、という考え方もあります。
6. **`execute` の行数：** 合計を返す案でよいか。

ご指定がなければ、論点 1〜6 はすべて上に書いた案で実装します。
