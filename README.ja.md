# mssql-simple: Haskell で書かれた SQL Server クライアントライブラリ

Microsoft SQL Server と Azure SQL のためのクライアントライブラリです。Haskell だけで書かれていて、
ODBC ドライバや C ライブラリは要りません。

**ドキュメント：[Haskell で SQL Server](https://mitsuji.github.io/mssql-simple/ja/)**
（[English](https://mitsuji.github.io/mssql-simple/)）

mssql-simple、HDBC-mssql（HRR を含む）、persistent-mssql のガイド、同じ操作を各ライブラリで並べた比較、
Microsoft Entra ID（パスワードなしでの Azure SQL への接続）、応用的なトピック、サンプルアプリを載せています。
サイトのコードは CI が SQL Server に対してビルド・実行しています（[site/examples](site/examples)）。

## 例

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Control.Exception (bracket)
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

main :: IO ()
main = do
  let settings = defaultConnectSettings { csHost = "localhost"
                                        , csDatabase = "master"
                                        , csAuthentication = SqlPassword "sa" "password"
                                        -- 自己署名証明書の開発用サーバーのとき
                                        , csTrustServerCertificate = True
                                        }
  bracket (connectWith settings) close $ \conn -> do
    [Only n] <- query conn "SELECT @a + @b" ["@a" =: (2 :: Int), "@b" =: (3 :: Int)] :: IO [Only Int]
    print n
```

## 特徴

* ODBC 非依存。Haskell だけで実装
* セッション全体の TLS 暗号化（TLS 1.2、TDS 8.0 の strict 暗号化）と証明書の検証
* TDS 7.4（SQL Server 2008 以降、Azure SQL Database、Azure SQL Managed Instance）
* Microsoft Entra ID のアクセストークン（[mssql-simple-entra](mssql-simple-entra)：マネージド ID、ワークロード ID、サービスプリンシパル、Azure CLI）
* 名前付きパラメータ、行からタプルやレコードへの変換（列の位置または名前で対応）
* ストアドプロシージャ（出力パラメータ、戻り値）、表値パラメータ、複数の結果セット
* バルクロード（`INSERT BULK`。値はテーブルの列の型に変換）
* トランザクション、大きな結果のストリーミング、タイムアウトや非同期例外によるキャンセル（接続はそのまま使えます）
* varchar を照合順序のコードページでデコード
* SQL Server 2017、2019、2022 と Azure SQL Database でテスト。GHC 9.2〜9.12

## 関連プロジェクト

* [ms-tds](https://github.com/mitsuji/ms-tds)：Haskell による TDS プロトコルの実装
* [HDBC-mssql](https://github.com/mitsuji/HDBC-mssql)：HDBC のドライバ
* [persistent-mssql](https://github.com/mitsuji/persistent-mssql)：persistent のバックエンド
* [mssql-simple-example](https://github.com/mitsuji/mssql-simple-example)：使用例
* [haskell-mssql-wp-like](https://github.com/mitsuji/haskell-mssql-wp-like)：サンプルの Web アプリケーション

## Todo

* MARS
* SSPI（Windows / Kerberos）認証
* 分散トランザクション
