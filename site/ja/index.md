---
title: 日本語
nav_order: 90
has_children: true
permalink: /ja/
---

# Haskell で SQL Server
{: .no_toc }

**Microsoft SQL Server** と **Azure SQL** のための、Haskell だけで書かれたライブラリです。
ODBC ドライバも FreeTDS も C ライブラリも要りません。TDS プロトコルを直接話し、
セッション全体を TLS で暗号化してサーバ証明書を検証します。Microsoft Entra ID
（旧 Azure AD）認証にも対応しています。
{: .fs-5 .fw-300 }

[はじめに](getting-started){: .btn .btn-primary .fs-5 .mb-4 .mb-md-0 .mr-2 }
[English](../){: .btn .fs-5 .mb-4 .mb-md-0 }

---

## ライブラリ

| パッケージ | 内容 | 向いている場面 |
|---|---|---|
| [mssql-simple](mssql-simple) | パラメータ付きの SQL、行からレコードへの変換、ストアドプロシージャ、表値パラメータ、バルクロード、ストリーミング | SQL を自分で書くとき。ほかのライブラリはこれの上に作られています |
| [HDBC-mssql](hdbc-mssql) | [HDBC](https://hackage.haskell.org/package/HDBC) のドライバ | HDBC や、型付きのクエリを書く [HRR (relational-record)](https://hackage.haskell.org/package/relational-query-HDBC) を使うとき |
| [persistent-mssql](persistent-mssql) | [persistent](https://hackage.haskell.org/package/persistent) のバックエンド | persistent（Yesod、Servant など）のエンティティやマイグレーションを使うとき |
| [beam-mssql](beam-mssql) | [beam](https://haskell-beam.github.io/beam/) のバックエンド | 型付きのクエリ（結合、集計、ウィンドウ関数）を Haskell で書き、beam-migrate を使うとき |
| [mssql-simple-entra](entra) | Microsoft Entra ID のトークン取得：マネージド ID、ワークロード ID、サービスプリンシパル、Azure CLI | パスワードなしで Azure SQL に接続するとき |
| [ms-tds](ms-tds) | TDS プロトコル：メッセージ、型、TLS の通信路 | 独自のクライアントを作るとき（ほかのライブラリが使っています） |

```
                     your application
        +--------------+------------------+-----------------+
        | HDBC / HRR   | persistent       | beam            |
        | HDBC-mssql   | persistent-mssql | beam-mssql      |
        +--------------+------------------+-----------------+
        | mssql-simple     (+ mssql-simple-entra: Entra ID) |
        +---------------------------------------------------+
        | ms-tds             (TDS protocol, TLS)            |
        +---------------------------------------------------+
     SQL Server 2008+ / Azure SQL Database / Managed Instance
```

すべて [Hackage](https://hackage.haskell.org/packages/search?terms=mssql) にあり、
beam-mssql 以外は [Stackage](https://www.stackage.org/) にもあります。

## 例

{% include snippets/simple/insert.md %}

{% include snippets/simple/select.md %}

このサイトのコード例は
[`site/examples`](https://github.com/mitsuji/mssql-simple/tree/master/site/examples)
にある完全なプログラムの一部です。CI が SQL Server に対してビルドして実行しているので、
公開されている版のライブラリでそのまま動きます。

## 特長

- **安全性**：セッション全体を暗号化します（TLS 1.2、TDS 8.0 の strict 暗号化なら TLS 1.3）。
  サーバ証明書とホスト名を検証します。
- **Azure SQL**：Entra ID 認証、Redirect 接続ポリシー、一時的なエラーの再試行。
- **型**：`nvarchar`、照合順序のコードページで読む `varchar`、`decimal`、
  `date` / `time` / `datetime2` / `datetimeoffset`、`uniqueidentifier`、
  `varbinary(max)` など。`NULL` は `Maybe` です。
- **ストリーミング**：大きな結果を 1 行ずつ処理できます。タイムアウトや非同期例外で
  要求を中断でき、接続はそのまま使えます。
- **性能**：30 万行を C のクライアントの約 1.6 倍の時間で読み込みます。多くの行は、表値パラメータやバルクロードでまとめて書き込めます。
  [性能](performance)のページを見てください。
- SQL Server 2017、2019、2022 と Azure SQL Database でテストしています。GHC 9.2 以降。

## サンプルアプリ

- [haskell-mssql-wp-like](https://github.com/mitsuji/haskell-mssql-wp-like)：
  WordPress 風の小さなブログ（Scotty + Vue）。データベースへのアクセスを
  mssql-simple、HDBC-mssql、HRR、persistent-mssql、beam-mssql の 5 通りで実装していて、
  どれを選んでも同じ API テストが通ります。[紹介ページ](wp-like)もあります。
