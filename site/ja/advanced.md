---
title: 応用的なトピック
parent: 日本語
nav_order: 7
---

# 応用的なトピック
{: .no_toc }

mssql-simple での接続プール、タイムアウトとキャンセル、メッセージ、複数の結果セット、再試行、証明書、読み取り専用レプリカです。
HDBC-mssql と persistent-mssql は同じ接続の上に作られているので、キャンセルと証明書の話はそれらにも当てはまります。
[サンプルプログラム](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/advanced/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## 接続プール {#connection-pools}

`Connection` は複数のスレッドから使えますが、リクエストは一つずつ順に送られます。リクエストを同時に実行したいとき（Web サーバーなど）は、
[resource-pool](https://hackage.haskell.org/package/resource-pool) などで接続のプールを持ちます。

{% include snippets/advanced/pool.md %}

{% include snippets/advanced/concurrent.md %}

`isBroken` が真になるのは、I/O エラー、プロトコルのエラー、サーバーが応答しなかったキャンセルのあとだけで、そのときだけ接続を捨てます。
SQL のエラー（`SqlError`）やタイムアウトのあとも、接続はそのまま使えます。

{: .note_ja }
persistent-mssql には独自のプール（`withMSSQLPool`、`createMSSQLPool`）があります。HDBC-mssql では、`connectMSSQL` と
`disconnect` で同じ形のプールを作ります。

## タイムアウトとキャンセル {#timeouts-and-cancellation}

`System.Timeout.timeout`、`killThread`、[async](https://hackage.haskell.org/package/async) の `cancel`、Web サーバーのリクエストタイムアウトなどで中断されたリクエストは、
**サーバー側でもキャンセル**され（ATTENTION メッセージ）、接続はそのまま使えます。応答の残りは、次のリクエストの前に読み捨てられます。

{% include snippets/advanced/timeout.md %}

`csCommandTimeout` は、接続のすべてのリクエストに上限を設けます。

{% include snippets/advanced/command-timeout.md %}

{: .important_ja }
キャンセルされた文は、自動ではロールバックされません。トランザクションの中ではロールバックしてください（`withTransaction`
は処理が中断されるとロールバックします）。または、バッチの最初で `SET XACT_ABORT ON` にします。

サーバーが 10 秒以内にキャンセルに応答しないときは、接続を閉じて壊れた接続として扱います。

## メッセージ {#messages}

{% include snippets/advanced/messages.md %}

`Info` は [ms-tds](https://hackage.haskell.org/package/ms-tds) の `Database.Tds.Message` にあります（依存関係に加えてください）。
`csOnMessage` を設定すると、その設定で作るすべての接続のハンドラになります。エラー（重大度 11 以上）はメッセージではなく、`SqlError` として投げられます。

## 複数の結果セット {#several-result-sets}

バッチやプロシージャは複数の結果セットを返せます。`queryMultiple` はそれを関数に渡し、関数は `nextResult` でそれぞれを（その型の行として）読みます。

{% include snippets/advanced/multiple.md %}

関数が読まなかった結果セットは読み飛ばされます。プロシージャでは `callProc` が同じことをします（[ストアドプロシージャ](mssql-simple#stored-procedures)を参照）。

## 再試行 {#retrying}

`connectWith` は一時的なエラーのときログインを再試行します（`csConnectRetryCount`、`csConnectRetryInterval`）。
自分の処理では、`isTransientError` でそうしたエラーを見分けられます。

{% include snippets/advanced/retry.md %}

再試行するのは、2 回実行してもよい処理だけにしてください。失敗した文も、ロールバックされたトランザクションの中でなければ、サーバーで実行済みのことがあります。

## 証明書と暗号化 {#certificates-and-encryption}

{% include snippets/advanced/tls.md %}

- セッション全体が暗号化されます。TLS 1.2（`EncryptMandatory`、既定）か、ログインの前に TLS 1.2 / 1.3 を確立する方式（`EncryptStrict`、TDS 8.0）です。
- 証明書は、システムの CA と `csCAFile` で、`csHostNameInCertificate`（既定は `csHost`）の名前について検証されます。
- `csTrustServerCertificate = True` はどの証明書も受け入れます。開発用のサーバーだけで使ってください。
- `ConnectInfo` を使う `connect`（0.7 より前の API）は、ログインだけを暗号化し、証明書を検証しません。`connectWith` を使ってください。

## 読み取り専用レプリカ {#read-only-replicas}

{% include snippets/advanced/replica.md %}

`ReadOnly` にすると、可用性グループのリスナー（または Azure SQL）が接続を読み取り可能なセカンダリに振り分けます。データはプライマリより少し遅れることがあります。

## varchar とコードページ {#varchar-and-code-pages}

`varchar`、`char`、`text` の列は、照合順序のコードページから `Text` にデコードされます。`Japanese_CI_AS` なら CP932、
`SQL_Latin1_General_CP1_CI_AS` なら CP1252、`_UTF8` の照合順序なら UTF-8 などです。`nvarchar`（UTF-16）は変換不要です。
`Text` のパラメータは `nvarchar` として送られます。`varchar` の列とはそのまま比較でき（サーバーが変換します）、文字列は
`nvarchar` の列に保存するのがおすすめです。
