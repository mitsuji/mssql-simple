---
title: Getting started
nav_order: 2
---

# Getting started
{: .no_toc }

1. TOC
{:toc}

## A SQL Server to try

The easiest is SQL Server in Docker (Linux, macOS, Windows with WSL 2):

```bash
docker run -d --name mssql -e ACCEPT_EULA=Y \
  -e 'MSSQL_SA_PASSWORD=<YourStrong@Passw0rd>' \
  -p 1433:1433 mcr.microsoft.com/mssql/server:2022-latest
```

The password must have at least 8 characters of three kinds (upper case,
lower case, digits, symbols). The server is ready a few seconds after the
container starts.

{: .note }
The examples use the `sa` login and trust the self-signed certificate of the
container (`csTrustServerCertificate = True`). That is for development only:
see [Connecting](mssql-simple#connecting) for production settings.

## The example database

Every example on this site uses one table, `dbo.customers`, in a database
named `example`. Create them with `sqlcmd` (it is in the container):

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

## Adding the library

With **cabal**, add the package to `build-depends` in your `.cabal` file:

```cabal
  build-depends:    base
                  , text
                  , mssql-simple        >= 0.8 && < 0.9
                  -- or, for HDBC:        HDBC, HDBC-mssql >= 0.2.1 && < 0.3
                  -- or, for persistent:  persistent, persistent-mssql >= 0.1.1 && < 0.2
                  -- or, for beam:        beam-core, beam-mssql >= 0.1.1 && < 0.2
                  -- for Entra ID:        mssql-simple-entra >= 0.1 && < 0.2
```

With **stack**, the packages are in Stackage. If the snapshot of your project
does not have them yet, add them to `extra-deps` in `stack.yaml`:

```yaml
extra-deps:
  - ms-tds-0.6.0.0
  - mssql-simple-0.8.0.0
```

No system library is needed: TLS is done in Haskell
([tls](https://hackage.haskell.org/package/tls)).

## The first program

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

Now go on with the library you use:

- [mssql-simple](mssql-simple): SQL with parameters
- [HDBC-mssql](hdbc-mssql): HDBC and HRR
- [persistent-mssql](persistent-mssql): persistent
- [beam-mssql](beam-mssql): beam

or compare them [side by side](comparison).
