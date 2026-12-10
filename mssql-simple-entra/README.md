# mssql-simple-entra

**Guide: [Microsoft Entra ID](https://mitsuji.github.io/mssql-simple/entra.html)**
([日本語](https://mitsuji.github.io/mssql-simple/ja/entra.html)): choosing a
credential, setting up Azure SQL, managed identity, workload identity, the
Azure CLI, GitHub Actions, troubleshooting.

Microsoft Entra ID (Azure AD) access tokens for
[mssql-simple](https://hackage.haskell.org/package/mssql-simple): connect to
Azure SQL Database / Managed Instance with a managed identity, workload
identity, service principal (client secret) or the Azure CLI.

```haskell
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Entra

main :: IO ()
main = do
  auth <- entraAuthentication defaultCredential  -- tokens are cached and refreshed
  conn <- connectWith defaultConnectSettings { csHost = "myserver.database.windows.net"
                                             , csDatabase = "mydb"
                                             , csAuthentication = auth
                                             }
  ...
```

`defaultCredential` tries, in order: a service principal (`AZURE_TENANT_ID` /
`AZURE_CLIENT_ID` / `AZURE_CLIENT_SECRET`), workload identity (AKS), the
managed identity (Azure Container Apps, App Service, Functions, VMs; set
`AZURE_CLIENT_ID` for a user-assigned identity) and the Azure CLI
(`az login`, for development).

The identity needs a user in the database:

```sql
CREATE USER [my-app] FROM EXTERNAL PROVIDER;
ALTER ROLE db_datareader ADD MEMBER [my-app];
```
