---
title: ms-tds
parent: 日本語
nav_order: 11
---

# ms-tds
{: .no_toc }

SQL Server の TDS（Tabular Data Stream）プロトコルを Haskell の値として表したライブラリです。メッセージ、応答のトークンストリーム、データ型を
[binary](https://hackage.haskell.org/package/binary) で読み書きします。このサイトのほかのライブラリはこれの上に作られていて、
直接使うのはプロトコルの層で作業するときだけです。
[Hackage](https://hackage.haskell.org/package/ms-tds) ·
[API リファレンス](https://hackage.haskell.org/package/ms-tds/docs/Database-Tds-Message.html) ·
[サンプルプログラム](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/tds/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## 中身 {#what-is-in-it}

| モジュール | |
|---|---|
| `Database.Tds.Message` | クライアントのメッセージ（`Prelogin`、`Login7`、`SqlBatch`、`RpcRequest`、アテンション、Entra ID のトークン）、サーバーの応答（`TokenStreams`：列のメタデータ、行、`DONE`、エラーとメッセージ、環境の変更、戻り値）、パケット |
| `Database.Tds.Message.DataStream` | 通信路上の SQL の型の値（`TypeInfo`、`RawBytes`） |
| `Database.Tds.Primitives.*` | decimal、money、日付と時刻、float、照合順序とそのコードページ |

TDS 7.1〜7.4（SQL Server 2000 SP1〜2022、Azure SQL）に対応しています。通信路（TCP と TLS。TDS 8.0 の、最初に TLS
を確立する接続も含む）は mssql-simple にあります。

## 例 {#an-example}

{% include snippets/tds/imports.md %}

{% include snippets/tds/batch.md %}

{% include snippets/tds/prelogin.md %}

{: .note_ja }
ms-tds はクライアントのメッセージを書き、サーバーの応答を読みます。クライアントに必要なのはこれです。`Login7`、`SqlBatch`、`RpcRequest`
を読むことと、トークンストリームを書くこと（サーバーやプロキシに必要なこと）は、まだ実装されていません。

## 使われているところ {#where-it-is-used}

[mssql-simple](mssql-simple) がこれらのメッセージを TCP と TLS で送り、トークンストリームを行、エラー、出力パラメータに変換します。
HDBC-mssql と persistent-mssql は mssql-simple を使います。リクエストが通信路でどう流れるかを見るには、mssql-simple の
`Database.MSSQLServer.Connection` と `Database.MSSQLServer.Query` を
[MS-TDS の仕様](https://learn.microsoft.com/openspecs/windows_protocols/ms-tds/)と合わせて読んでください。
