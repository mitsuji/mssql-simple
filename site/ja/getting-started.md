---
title: はじめに
parent: 日本語
nav_order: 1
---

# はじめに
{: .no_toc }

1. TOC
{:toc}

## 試すための SQL Server

いちばん簡単なのは Docker の SQL Server です（Linux、macOS、WSL 2 の Windows）。

```bash
docker run -d --name mssql -e ACCEPT_EULA=Y \
  -e 'MSSQL_SA_PASSWORD=<YourStrong@Passw0rd>' \
  -p 1433:1433 mcr.microsoft.com/mssql/server:2022-latest
```

パスワードは 8 文字以上で、大文字・小文字・数字・記号のうち 3 種類を含める必要があります。
コンテナが起動して数秒後に、サーバが使えるようになります。

{: .note_ja }
コード例では `sa` でログインし、コンテナの自己署名証明書を信頼します
（`csTrustServerCertificate = True`）。これは開発用です。本番の設定は
[接続](mssql-simple#connecting) を見てください。

## サンプルのデータベース {#the-example-database}

このサイトのコード例はすべて、`example` というデータベースの `dbo.customers`
という 1 つの表を使います。`sqlcmd`（コンテナに入っています）で作ります。

```bash
docker exec -it mssql /opt/mssql-tools18/bin/sqlcmd -C -S localhost -U sa \
  -P '<YourStrong@Passw0rd>' -Q "CREATE DATABASE example"

docker exec -it mssql /opt/mssql-tools18/bin/sqlcmd -C -S localhost -U sa \
  -P '<YourStrong@Passw0rd>' -d example -Q "
CREATE TABLE dbo.customers (
  id         int IDENTITY(1,1) PRIMARY KEY,
  name       nvarchar(100) NOT NULL,
  email      nvarchar(200) NULL,
  created_at datetime2 NOT NULL DEFAULT SYSUTCDATETIME()
)"
```

## ライブラリの追加

**cabal** では、`.cabal` ファイルの `build-depends` にパッケージを書きます。

```cabal
  build-depends:    base
                  , text
                  , mssql-simple        >= 0.8 && < 0.9
                  -- or, for HDBC:        HDBC, HDBC-mssql >= 0.2.1 && < 0.3
                  -- or, for persistent:  persistent, persistent-mssql >= 0.1.1 && < 0.2
                  -- or, for beam:        beam-core, beam-mssql >= 0.1.1 && < 0.2
                  -- for Entra ID:        mssql-simple-entra >= 0.1 && < 0.2
```

**stack** では、パッケージは Stackage にあります。プロジェクトのスナップショットに
まだ入っていなければ、`stack.yaml` の `extra-deps` に書きます。

```yaml
extra-deps:
  - ms-tds-0.6.0.0
  - mssql-simple-0.8.0.0
```

システムのライブラリは要りません。TLS も Haskell
（[tls](https://hackage.haskell.org/package/tls)）で処理します。

## 最初のプログラム

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (bracket)
{% include snippets/simple/imports.hs %}
{% include snippets/simple/settings.hs %}
main :: IO ()
main = bracket (connectWith settings) close $ \conn -> do
  [Only n] <- query_ conn "SELECT COUNT(*) FROM dbo.customers" :: IO [Only Int]
  print n
```

続きは、使うライブラリのページへ。

- [mssql-simple](mssql-simple)：パラメータ付きの SQL
- [HDBC-mssql](hdbc-mssql)：HDBC と HRR
- [persistent-mssql](persistent-mssql)：persistent
- [beam-mssql](beam-mssql)：beam

[ライブラリの比較](comparison)もあります。
