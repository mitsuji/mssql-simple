---
title: ms-tds
nav_order: 10
---

# ms-tds
{: .no_toc }

The TDS (Tabular Data Stream) protocol of SQL Server as Haskell values:
the messages, the token streams of the responses and the data types, written
and read with [binary](https://hackage.haskell.org/package/binary). The other
libraries of this site are built on it; you need it only to work at the level
of the protocol.
[Hackage](https://hackage.haskell.org/package/ms-tds) ·
[API reference](https://hackage.haskell.org/package/ms-tds/docs/Database-Tds-Message.html) ·
[Example program](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/tds/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## What is in it

| Module | |
|---|---|
| `Database.Tds.Message` | Client messages (`Prelogin`, `Login7`, `SqlBatch`, `RpcRequest`, attention, the Entra ID token), server responses (`TokenStreams`: column metadata, rows, `DONE`, errors and messages, environment changes, return values), packets |
| `Database.Tds.Message.DataStream` | The values of the SQL types on the wire (`TypeInfo`, `RawBytes`) |
| `Database.Tds.Primitives.*` | Decimal, money, date and time, float, collations and their code pages |

It covers TDS 7.1 to 7.4 (SQL Server 2000 SP1 to 2022, Azure SQL). The
transport (TCP and TLS, also the TLS-first connection of TDS 8.0) is in
mssql-simple.

## An example

{% include snippets/tds/imports.md %}

{% include snippets/tds/batch.md %}

{% include snippets/tds/prelogin.md %}

{: .note }
ms-tds writes the client messages and reads the server responses, which is
what a client needs. Reading `Login7`, `SqlBatch` and `RpcRequest`, and
writing token streams (what a server or a proxy would need), are not
implemented yet.

## Where it is used

[mssql-simple](mssql-simple) sends these messages over TCP and TLS, and turns
the token streams into rows, errors and output parameters; HDBC-mssql and
persistent-mssql use mssql-simple. To see how a request goes on the wire, read
`Database.MSSQLServer.Connection` and `Database.MSSQLServer.Query` of
mssql-simple with the
[MS-TDS specification](https://learn.microsoft.com/openspecs/windows_protocols/ms-tds/).
