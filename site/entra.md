---
title: Microsoft Entra ID
nav_order: 7
---

# Microsoft Entra ID
{: .no_toc }

Connect to Azure SQL Database and Azure SQL Managed Instance without a
password: with the managed identity of the app on Azure, with workload
identity on AKS, with your own account (`az login`) during development, or
with a service principal.
[mssql-simple-entra on Hackage](https://hackage.haskell.org/package/mssql-simple-entra) ·
[API reference](https://hackage.haskell.org/package/mssql-simple-entra/docs/Database-MSSQLServer-Entra.html) ·
[Example program](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/entra/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## How it works

Microsoft Entra ID (formerly Azure Active Directory) issues **access tokens**
for Azure SQL (the resource `https://database.windows.net/`). The client
sends the token at login instead of a user name and a password, and the
server checks it and maps the identity in it to a user of the database.

So there are two sides:

1. **The program** gets a token: from the managed identity endpoint of the
   Azure resource it runs on, from Entra ID with a secret or a federated
   token, or from the Azure CLI. This is what
   [mssql-simple-entra](https://hackage.haskell.org/package/mssql-simple-entra)
   does.
2. **The database** knows the identity: the server has an Entra
   administrator, and the database has a user made `FROM EXTERNAL PROVIDER`
   for the identity, with the permissions it needs.

No password is stored anywhere: on Azure, the platform gives the identity to
the app; during development, `az login` does.

## Quick start

Add `mssql-simple-entra` to the dependencies:

```
build-depends: mssql-simple, mssql-simple-entra >= 0.1 && < 0.2
```

{% include snippets/entra/imports.md %}

{% include snippets/entra/quickstart.md %}

`defaultCredential` tries these in order and uses the first one that gives a
token (as `DefaultAzureCredential` of the Azure SDKs):

| | Used when | Environment variables |
|---|---|---|
| 1. Service principal with a secret | the three variables are set | `AZURE_TENANT_ID`, `AZURE_CLIENT_ID`, `AZURE_CLIENT_SECRET` |
| 2. Workload identity | `AZURE_FEDERATED_TOKEN_FILE` is set (AKS sets it) | `AZURE_TENANT_ID`, `AZURE_CLIENT_ID`, `AZURE_FEDERATED_TOKEN_FILE` |
| 3. Managed identity | the program runs on Azure | `AZURE_CLIENT_ID` for a user-assigned identity |
| 4. Azure CLI | `az login` was run | |

So the same program uses the managed identity on Azure and your account on
your machine, with no change.

{: .note }
On a machine outside Azure, the managed identity step asks the instance
metadata service, which does not answer there: `defaultCredential` waits up
to 6 seconds before it tries the Azure CLI. Use `azureCli` directly during
development to skip the wait.

## Choosing a credential

| Where the program runs | Credential | The database user is named after |
|---|---|---|
| Azure Container Apps, App Service, Functions | managed identity | the app (system-assigned) or the identity (user-assigned) |
| Azure VM, VM scale set | managed identity | the VM or the identity |
| AKS | workload identity | the user-assigned identity |
| Your machine | Azure CLI | your account |
| GitHub Actions | Azure CLI, after `azure/login` with OIDC | the app registration |
| Outside Azure, no other way | service principal with a secret | the app registration |

Prefer a managed identity or workload identity: there is no secret to keep
and rotate. A client secret expires, and must be kept out of the source and
the image.

To use one credential, or your own order, give it instead of
`defaultCredential`:

{% include snippets/entra/sources.md %}

## Setting up Azure SQL

The commands use the [Azure CLI](https://learn.microsoft.com/cli/azure/);
the portal can do the same. Set these first:

```bash
RG=my-resource-group      # the resource group of the SQL server
SERVER=myserver           # myserver.database.windows.net
DB=mydb
```

### 1. An Entra administrator for the server {#entra-administrator}

The administrator can create the users of the identities. A group is
convenient: its members are all administrators.

```bash
az sql server ad-admin create -g "$RG" -s "$SERVER" \
  --display-name "SQL Admins" --object-id "$(az ad group show -g 'SQL Admins' --query id -o tsv)"
```

Optionally, turn off SQL authentication (passwords) altogether:

```bash
az sql server ad-only-auth enable -g "$RG" -n "$SERVER"
```

### 2. The network {#network}

The server accepts only the addresses its firewall allows:

```bash
# your machine (development)
az sql server firewall-rule create -g "$RG" -s "$SERVER" -n my-pc \
  --start-ip-address 203.0.113.10 --end-ip-address 203.0.113.10
# apps on Azure whose outbound address is not fixed (Container Apps, App Service ...)
az sql server firewall-rule create -g "$RG" -s "$SERVER" -n AllowAllWindowsAzureIps \
  --start-ip-address 0.0.0.0 --end-ip-address 0.0.0.0
```

The second rule lets in every address of Azure, other customers' included:
the login still needs a token of an identity that has a user in the
database. A private endpoint or a virtual network rule is tighter.

{: .note }
From inside Azure, the gateway **redirects** the connection to the node of
the database (the connection policy `Default` or `Redirect`); mssql-simple
follows it. The node listens on the ports 11000 to 11999, so they must be
open for outbound traffic, as 1433.

### 3. A user for the identity {#database-user}

Connect to **the database** (not `master`) as the Entra administrator, with
the query editor of the portal, Azure Data Studio, SSMS or `sqlcmd -G`, and
create the user, named as in the table above:

```sql
CREATE USER [my-app] FROM EXTERNAL PROVIDER;

ALTER ROLE db_datareader ADD MEMBER [my-app];
ALTER ROLE db_datawriter ADD MEMBER [my-app];
GRANT EXECUTE TO [my-app];          -- stored procedures
```

For yourself during development, use your account
(`CREATE USER [alice@example.com] FROM EXTERNAL PROVIDER`), or be a member of
the administrator group.

Grant only what the program needs. `db_owner` or `db_ddladmin` are only for a
program that changes the schema (as persistent's `runMigration` does).

## On Azure: managed identity

Turn on the identity of the app:

```bash
# Container Apps
az containerapp identity assign -g "$RG" -n my-app --system-assigned
# App Service, Functions
az webapp identity assign -g "$RG" -n my-app
```

Then create the user `[my-app]` in the database (step 3). Nothing else is
needed in the program: `defaultCredential` finds the identity endpoint
(`IDENTITY_ENDPOINT`, set by the platform) and gets the token there.

A **user-assigned** identity is a resource of its own, which several apps can
share and which outlives them. Assign it, and give its client ID to the
program:

```bash
az identity create -g "$RG" -n my-identity
az containerapp identity assign -g "$RG" -n my-app \
  --user-assigned "$(az identity show -g "$RG" -n my-identity --query id -o tsv)"
az containerapp update -g "$RG" -n my-app \
  --set-env-vars AZURE_CLIENT_ID="$(az identity show -g "$RG" -n my-identity --query clientId -o tsv)"
```

The database user is then `[my-identity]`.

## On AKS: workload identity

With [workload identity](https://learn.microsoft.com/azure/aks/workload-identity-overview),
a Kubernetes service account is trusted by a user-assigned identity (a
federated credential), and the pods of that service account get its tokens:

1. Enable the OIDC issuer and workload identity on the cluster
   (`az aks update --enable-oidc-issuer --enable-workload-identity`).
2. Create a user-assigned identity and a federated credential for the
   service account (`az identity federated-credential create`).
3. Annotate the service account with `azure.workload.identity/client-id`,
   and label the pods `azure.workload.identity/use: "true"`.

The webhook of AKS then sets `AZURE_CLIENT_ID`, `AZURE_TENANT_ID` and
`AZURE_FEDERATED_TOKEN_FILE` in the pods, and `defaultCredential` (or
`workloadIdentity`) uses them. The token file is rotated; it is read again
for each new token. The database user is named after the identity.

## Development: Azure CLI

```bash
az login
```

`azureCli` runs `az account get-access-token` for each new token (Azure CLI
2.54 or later). The database user is your account, and the firewall must let
in your address (step 2).

## GitHub Actions

Log in with [azure/login](https://github.com/Azure/login) and OpenID Connect
(no secret: a federated credential of an app registration trusts the
workflow), then the program uses the Azure CLI of the runner:

```yaml
permissions:
  id-token: write
  contents: read
steps:
  - uses: azure/login@v2
    with:
      client-id: ${{ vars.AZURE_CLIENT_ID }}
      tenant-id: ${{ vars.AZURE_TENANT_ID }}
      subscription-id: ${{ vars.AZURE_SUBSCRIPTION_ID }}
  - run: cabal test my-azure-tests   # uses azureCli
```

The database user is named after the app registration, and the firewall
must let in the runner (its address changes with each run).

## Service principal with a secret

When nothing else is possible (a server outside Azure, another cloud), an
app registration with a client secret works everywhere: set
`AZURE_TENANT_ID`, `AZURE_CLIENT_ID` and `AZURE_CLIENT_SECRET` (from a
secret store, not the source), or use `clientSecret`. The database user is
named after the app registration.

## Connection settings for Azure SQL

{% include snippets/entra/settings.md %}

- The connection is always encrypted, and the certificate of
  `*.database.windows.net` is validated against the system's CAs: do not set
  `csTrustServerCertificate`.
- `csEncrypt = EncryptStrict` (TDS 8.0, TLS before anything else) works
  with Azure SQL too.
- The login is retried on the transient errors of Azure SQL (40613 the
  database is not available yet, 40501 busy, 49918 ...), not on a refused
  login.
- The token is needed only at login. For a pool, make `entraAuthentication`
  once: all the connections share the cached token.

## HDBC-mssql and persistent-mssql

They take the same `ConnectSettings`, so the authentication is the same:

{% include snippets/entra/other-libraries.md %}

## Troubleshooting

{% include snippets/entra/errors.md %}

| Error | Cause |
|---|---|
| `EntraError "no credential succeeded: ..."` | No credential gave a token. The message has the reason of each. |
| `managed identity: ... 400` / `identity not found` | The app has no identity, or `AZURE_CLIENT_ID` is not the client ID of one assigned to it. |
| `IMDS did not answer` | Not on Azure (or on Container Apps / App Service without an identity). |
| `azure cli: ... expires_on is missing` | The Azure CLI is older than 2.54. |
| `AADSTS...` in the message | Entra ID refused the request: the tenant, the client ID, the secret (expired?) or the federated credential (its subject) is wrong. |
| `AuthError` 18456 `Login failed for user '<token-identified principal>'` | The token is valid, but the database has no user for the identity: create it in the database you connect to, not in `master`. |
| 40615 `Client with IP address ... is not allowed` | The firewall (step 2). |
| 40613 `Database ... is not currently available` | A serverless database is resuming; the login is retried (`csConnectRetryCount`). |
| A timeout after the first login packets, from inside Azure | The redirect: the ports 11000 to 11999 are closed. |
| 229 / 262 `... permission denied` | The user exists, but lacks the role or the grant (step 3). |

## Tested

The repository of mssql-simple has two workflows run against Azure SQL
Database:
[azure-sql.yml](https://github.com/mitsuji/mssql-simple/blob/master/.github/workflows/azure-sql.yml)
logs in from a GitHub runner with the token of the Azure CLI (after OIDC),
and [azure.yml](https://github.com/mitsuji/mssql-simple/blob/master/.github/workflows/azure.yml)
runs a job on Azure Container Apps that logs in with its system-assigned or
user-assigned managed identity, through the redirect of the gateway, with
both `EncryptMandatory` and `EncryptStrict`. The client secret, the managed
identity endpoint and the token cache are tested against stand-in servers;
workload identity has not been tested on AKS yet.
