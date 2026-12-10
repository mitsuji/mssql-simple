---
title: Advanced topics
nav_order: 8
---

# Advanced topics
{: .no_toc }

Connection pools, timeouts and cancellation, messages, several result sets,
retries, certificates and read-only replicas, with mssql-simple. HDBC-mssql
and persistent-mssql are built on the same connection, so what is said here
of cancellation and certificates holds for them too.
[Example program](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/advanced/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## Connection pools

A `Connection` can be used from several threads: their requests are sent
one after another. To run requests at the same time (a web server), keep a
pool of connections, for example with
[resource-pool](https://hackage.haskell.org/package/resource-pool):

{% include snippets/advanced/pool.md %}

{% include snippets/advanced/concurrent.md %}

`isBroken` is true after an I/O error, a protocol error, or a cancellation
that the server did not acknowledge: only then is the connection dropped. An
error of SQL (`SqlError`) or a timeout leaves it usable.

{: .note }
persistent-mssql has its own pool (`withMSSQLPool`, `createMSSQLPool`). For
HDBC-mssql, use the same pattern with `connectMSSQL` and `disconnect`.

## Timeouts and cancellation

A request that is interrupted, by `System.Timeout.timeout`, `killThread`,
`cancel` of [async](https://hackage.haskell.org/package/async) or the request
timeout of a web server, is **cancelled on the server** (an ATTENTION
message), and the connection stays usable: the rest of the response is read
and discarded before the next request.

{% include snippets/advanced/timeout.md %}

`csCommandTimeout` sets a limit for every request of a connection:

{% include snippets/advanced/command-timeout.md %}

{: .important }
A cancelled statement is not rolled back by itself. Inside a transaction,
roll it back: `withTransaction` does when the action is interrupted. Or begin
the batch with `SET XACT_ABORT ON`.

When the server does not acknowledge the cancellation within 10 seconds, the
connection is closed and marked broken.

## Messages

{% include snippets/advanced/messages.md %}

`Info` comes from `Database.Tds.Message` of
[ms-tds](https://hackage.haskell.org/package/ms-tds) (add it to the
dependencies). `csOnMessage` sets the handler of every connection made with
the settings. Errors (severity 11 or more) are not messages: they are thrown
as `SqlError`.

## Several result sets

A batch or a procedure can return several result sets. `queryMultiple` gives
them to a function, which reads each with `nextResult` (as rows of its type):

{% include snippets/advanced/multiple.md %}

The result sets that the function does not read are skipped. For a
procedure, `callProc` does the same (see
[Stored procedures](mssql-simple#stored-procedures)).

## Retrying

`connectWith` retries the login on transient errors
(`csConnectRetryCount`, `csConnectRetryInterval`). For your own operations,
`isTransientError` tells these errors:

{% include snippets/advanced/retry.md %}

Retry only what can run twice: a statement that failed may have been run by
the server, unless it was in a transaction that was rolled back.

## Certificates and encryption

{% include snippets/advanced/tls.md %}

- The whole session is encrypted, with TLS 1.2 (`EncryptMandatory`, the
  default) or TLS 1.2 / 1.3 before the login (`EncryptStrict`, TDS 8.0).
- The certificate is validated against the system's CAs and `csCAFile`, for
  the name `csHostNameInCertificate` (default: `csHost`).
- `csTrustServerCertificate = True` accepts any certificate: for development
  servers only.
- `connect` with `ConnectInfo` (the API before 0.7) encrypts only the login
  and does not validate the certificate; use `connectWith`.

## Read-only replicas

{% include snippets/advanced/replica.md %}

With `ReadOnly`, a listener of an availability group (or Azure SQL) sends
the connection to a readable secondary. The data may be a little behind the
primary.

## varchar and code pages

`varchar`, `char` and `text` columns are decoded into `Text` from the code
page of their collation: CP932 for `Japanese_CI_AS`, CP1252 for
`SQL_Latin1_General_CP1_CI_AS`, UTF-8 for the `_UTF8` collations, and so on.
`nvarchar` (UTF-16) needs no conversion. Parameters of `Text` are sent as
`nvarchar`; compare them with `varchar` columns as they are (the server
converts), or store text in `nvarchar` columns.
