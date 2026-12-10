---
title: Microsoft Entra ID
parent: 日本語
nav_order: 6
---

# Microsoft Entra ID
{: .no_toc }

パスワードなしで Azure SQL Database と Azure SQL Managed Instance に接続します。Azure
上ではアプリのマネージド ID、AKS ではワークロード ID、開発中は自分のアカウント（`az login`）、
あるいはサービスプリンシパルを使います。
[Hackage の mssql-simple-entra](https://hackage.haskell.org/package/mssql-simple-entra) ·
[API リファレンス](https://hackage.haskell.org/package/mssql-simple-entra/docs/Database-MSSQLServer-Entra.html) ·
[サンプルプログラム](https://github.com/mitsuji/mssql-simple/blob/master/site/examples/entra/Main.hs)
{: .fs-5 .fw-300 }

1. TOC
{:toc}

## しくみ {#how-it-works}

Microsoft Entra ID（旧 Azure Active Directory）は、Azure SQL（リソース
`https://database.windows.net/`）向けの**アクセストークン**を発行します。クライアントはログイン時に、
ユーザー名とパスワードの代わりにこのトークンを送ります。サーバーはトークンを検証し、その中の ID
をデータベースのユーザーに対応させます。

つまり、準備は二つの側で必要です。

1. **プログラム**がトークンを取得します。取得先は、動いている Azure リソースのマネージド ID
   エンドポイント、シークレットやフェデレーションのトークンを使った Entra ID、または Azure CLI です。
   これを行うのが [mssql-simple-entra](https://hackage.haskell.org/package/mssql-simple-entra) です。
2. **データベース**がその ID を知っています。サーバーには Entra 管理者がいて、データベースにはその
   ID 用に `FROM EXTERNAL PROVIDER` で作ったユーザーがあり、必要な権限が付いています。

パスワードはどこにも保存しません。Azure 上ではプラットフォームがアプリに ID を与え、開発中は
`az login` がその役割をします。

## はじめに {#quick-start}

依存関係に `mssql-simple-entra` を加えます。

```
build-depends: mssql-simple, mssql-simple-entra >= 0.1 && < 0.2
```

{% include snippets/entra/imports.md %}

{% include snippets/entra/quickstart.md %}

`defaultCredential` は次の順に試し、最初にトークンが取れたものを使います（Azure SDK の
`DefaultAzureCredential` と同じ考え方です）。

| | 使われる条件 | 環境変数 |
|---|---|---|
| 1. シークレットを使うサービスプリンシパル | 3 つの変数が設定されている | `AZURE_TENANT_ID`、`AZURE_CLIENT_ID`、`AZURE_CLIENT_SECRET` |
| 2. ワークロード ID | `AZURE_FEDERATED_TOKEN_FILE` が設定されている（AKS が設定します） | `AZURE_TENANT_ID`、`AZURE_CLIENT_ID`、`AZURE_FEDERATED_TOKEN_FILE` |
| 3. マネージド ID | Azure 上で動いている | ユーザー割り当て ID なら `AZURE_CLIENT_ID` |
| 4. Azure CLI | `az login` 済み | |

そのため同じプログラムが、Azure 上ではマネージド ID を、手元のマシンでは自分のアカウントを、変更なしで使います。

{: .note_ja }
Azure の外のマシンでは、マネージド ID の段階でインスタンスメタデータサービスに問い合わせますが、
応答がありません。`defaultCredential` は Azure CLI を試すまでに最大 6 秒待ちます。開発中は
`azureCli` を直接使うと、この待ち時間がなくなります。

## 資格情報の選び方 {#choosing-a-credential}

| プログラムが動く場所 | 資格情報 | データベースのユーザー名 |
|---|---|---|
| Azure Container Apps、App Service、Functions | マネージド ID | アプリ名（システム割り当て）または ID 名（ユーザー割り当て） |
| Azure VM、VM スケールセット | マネージド ID | VM 名または ID 名 |
| AKS | ワークロード ID | ユーザー割り当て ID の名前 |
| 手元のマシン | Azure CLI | 自分のアカウント |
| GitHub Actions | OIDC で `azure/login` したあとの Azure CLI | アプリ登録の名前 |
| Azure の外で、ほかに方法がない | シークレットを使うサービスプリンシパル | アプリ登録の名前 |

できるだけマネージド ID かワークロード ID を使ってください。保管やローテーションの必要なシークレットがありません。
クライアントシークレットには有効期限があり、ソースやイメージに含めないよう管理する必要があります。

一つの資格情報だけ、あるいは独自の順番で使うときは、`defaultCredential` の代わりに渡します。

{% include snippets/entra/sources.md %}

## Azure SQL の準備 {#setting-up-azure-sql}

コマンドは [Azure CLI](https://learn.microsoft.com/cli/azure/) です。ポータルでも同じことができます。先に次の値を設定します。

```bash
RG=my-resource-group      # SQL サーバーのリソースグループ
SERVER=myserver           # myserver.database.windows.net
DB=mydb
```

### 1. サーバーの Entra 管理者 {#1-an-entra-administrator-for-the-server}

管理者は、ID 用のユーザーを作れます。グループにしておくと、そのメンバー全員が管理者になるので便利です。

```bash
az sql server ad-admin create -g "$RG" -s "$SERVER" \
  --display-name "SQL Admins" --object-id "$(az ad group show -g 'SQL Admins' --query id -o tsv)"
```

必要なら、SQL 認証（パスワード）を無効にします。

```bash
az sql server ad-only-auth enable -g "$RG" -n "$SERVER"
```

### 2. ネットワーク {#2-the-network}

サーバーは、ファイアウォールで許可したアドレスからの接続だけを受け付けます。

```bash
# 手元のマシン（開発用）
az sql server firewall-rule create -g "$RG" -s "$SERVER" -n my-pc \
  --start-ip-address 203.0.113.10 --end-ip-address 203.0.113.10
# 送信元アドレスが固定されない Azure 上のアプリ（Container Apps、App Service など）
az sql server firewall-rule create -g "$RG" -s "$SERVER" -n AllowAllWindowsAzureIps \
  --start-ip-address 0.0.0.0 --end-ip-address 0.0.0.0
```

2 つめのルールは、他の利用者のものも含め Azure のすべてのアドレスからの接続を通します。それでもログインには、
データベースにユーザーがある ID のトークンが必要です。プライベートエンドポイントや仮想ネットワークのルールなら、より厳しく絞れます。

{: .note_ja }
Azure 内からの接続では、ゲートウェイが接続をデータベースのノードへ**リダイレクト**します（接続ポリシーが
`Default` または `Redirect` のとき）。mssql-simple はこれに従います。ノードはポート 11000〜11999
で待ち受けているので、1433 と同じくこれらのポートへの送信を許可しておく必要があります。

### 3. ID 用のユーザー {#3-a-user-for-the-identity}

Entra 管理者で（`master` ではなく）**対象のデータベース**に接続し、上の表の名前でユーザーを作ります。
接続には、ポータルのクエリ エディター、Azure Data Studio、SSMS、`sqlcmd -G` などを使います。

```sql
CREATE USER [my-app] FROM EXTERNAL PROVIDER;

ALTER ROLE db_datareader ADD MEMBER [my-app];
ALTER ROLE db_datawriter ADD MEMBER [my-app];
GRANT EXECUTE TO [my-app];          -- ストアドプロシージャ
```

開発中の自分用には、自分のアカウントのユーザーを作るか（`CREATE USER [alice@example.com] FROM EXTERNAL PROVIDER`）、
管理者グループのメンバーになります。

権限はプログラムに必要なものだけを付けてください。`db_owner` や `db_ddladmin` は、スキーマを変更するプログラム
（persistent の `runMigration` など）にだけ必要です。

## Azure 上：マネージド ID {#on-azure-managed-identity}

アプリの ID を有効にします。

```bash
# Container Apps
az containerapp identity assign -g "$RG" -n my-app --system-assigned
# App Service、Functions
az webapp identity assign -g "$RG" -n my-app
```

次に、データベースにユーザー `[my-app]` を作ります（手順 3）。プログラム側ですることはありません。
`defaultCredential` が、プラットフォームの設定する `IDENTITY_ENDPOINT` から ID のエンドポイントを見つけ、トークンを取得します。

**ユーザー割り当て** ID は独立したリソースで、複数のアプリで共有でき、アプリを削除しても残ります。
アプリに割り当て、そのクライアント ID をプログラムに渡します。

```bash
az identity create -g "$RG" -n my-identity
az containerapp identity assign -g "$RG" -n my-app \
  --user-assigned "$(az identity show -g "$RG" -n my-identity --query id -o tsv)"
az containerapp update -g "$RG" -n my-app \
  --set-env-vars AZURE_CLIENT_ID="$(az identity show -g "$RG" -n my-identity --query clientId -o tsv)"
```

このときデータベースのユーザーは `[my-identity]` です。

## AKS：ワークロード ID {#on-aks-workload-identity}

[ワークロード ID](https://learn.microsoft.com/azure/aks/workload-identity-overview) では、ユーザー割り当て
ID が Kubernetes のサービスアカウントを信頼し（フェデレーション資格情報）、そのサービスアカウントの Pod
がトークンを得られます。

1. クラスターで OIDC 発行者とワークロード ID を有効にします
   （`az aks update --enable-oidc-issuer --enable-workload-identity`）。
2. ユーザー割り当て ID と、サービスアカウント用のフェデレーション資格情報を作ります
   （`az identity federated-credential create`）。
3. サービスアカウントに `azure.workload.identity/client-id` の注釈を付け、Pod に
   `azure.workload.identity/use: "true"` のラベルを付けます。

すると AKS の Webhook が Pod に `AZURE_CLIENT_ID`、`AZURE_TENANT_ID`、`AZURE_FEDERATED_TOKEN_FILE`
を設定し、`defaultCredential`（または `workloadIdentity`）がそれを使います。トークンファイルはローテーションされるので、
新しいトークンを取るたびに読み直します。データベースのユーザー名は ID の名前です。

## 開発中：Azure CLI {#development-azure-cli}

```bash
az login
```

`azureCli` は、新しいトークンが必要になるたびに `az account get-access-token` を実行します（Azure CLI
2.54 以降）。データベースのユーザーは自分のアカウントで、ファイアウォールで自分のアドレスを許可しておく必要があります（手順 2）。

## GitHub Actions {#github-actions}

[azure/login](https://github.com/Azure/login) と OpenID Connect でログインし（シークレットは不要です。
アプリ登録のフェデレーション資格情報がワークフローを信頼します）、プログラムはランナーの Azure CLI を使います。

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
  - run: cabal test my-azure-tests   # azureCli を使う
```

データベースのユーザー名はアプリ登録の名前です。ファイアウォールでランナーを許可する必要があります（アドレスは実行ごとに変わります）。

## シークレットを使うサービスプリンシパル {#service-principal-with-a-secret}

ほかに方法がないとき（Azure の外のサーバー、別のクラウド）は、クライアントシークレット付きのアプリ登録がどこでも使えます。
`AZURE_TENANT_ID`、`AZURE_CLIENT_ID`、`AZURE_CLIENT_SECRET` を（ソースではなくシークレットストアから）設定するか、
`clientSecret` を使います。データベースのユーザー名はアプリ登録の名前です。

## Azure SQL 向けの接続設定 {#connection-settings-for-azure-sql}

{% include snippets/entra/settings.md %}

- 接続は常に暗号化され、`*.database.windows.net` の証明書はシステムの CA で検証されます。
  `csTrustServerCertificate` は設定しないでください。
- `csEncrypt = EncryptStrict`（TDS 8.0。最初に TLS を確立します）も Azure SQL で使えます。
- ログインは Azure SQL の一時的なエラー（40613 データベースがまだ使えない、40501 ビジー、49918 など）では再試行されますが、
  ログインを拒否されたときは再試行しません。
- トークンが必要なのはログインのときだけです。プールでは `entraAuthentication` を一度だけ作れば、すべての接続がキャッシュしたトークンを共有します。

## HDBC-mssql と persistent-mssql {#hdbc-mssql-and-persistent-mssql}

同じ `ConnectSettings` を取るので、認証も同じです。

{% include snippets/entra/other-libraries.md %}

## うまくいかないとき {#troubleshooting}

{% include snippets/entra/errors.md %}

| エラー | 原因 |
|---|---|
| `EntraError "no credential succeeded: ..."` | どの資格情報でもトークンが取れませんでした。メッセージにそれぞれの理由があります。 |
| `managed identity: ... 400` / `identity not found` | アプリに ID がないか、`AZURE_CLIENT_ID` が割り当てた ID のクライアント ID ではありません。 |
| `IMDS did not answer` | Azure 上ではありません（または ID のない Container Apps、App Service です）。 |
| `azure cli: ... expires_on is missing` | Azure CLI が 2.54 より古いです。 |
| メッセージに `AADSTS...` | Entra ID が要求を拒否しました。テナント、クライアント ID、シークレット（期限切れ？）、フェデレーション資格情報（subject）のどれかが違います。 |
| `AuthError` 18456 `Login failed for user '<token-identified principal>'` | トークンは有効ですが、データベースにその ID のユーザーがありません。`master` ではなく、接続するデータベースに作ってください。 |
| 40615 `Client with IP address ... is not allowed` | ファイアウォールです（手順 2）。 |
| 40613 `Database ... is not currently available` | サーバーレスのデータベースが再開中です。ログインは再試行されます（`csConnectRetryCount`）。 |
| Azure 内から、最初のログインのパケットのあとでタイムアウトする | リダイレクトです。ポート 11000〜11999 が閉じています。 |
| 229 / 262 `... permission denied` | ユーザーはありますが、ロールや権限が足りません（手順 3）。 |

## 確認状況 {#tested}

mssql-simple のリポジトリには、Azure SQL Database に対して実行するワークフローが 2 つあります。
[azure-sql.yml](https://github.com/mitsuji/mssql-simple/blob/master/.github/workflows/azure-sql.yml)
は GitHub のランナーから、（OIDC のあとの）Azure CLI のトークンでログインします。
[azure.yml](https://github.com/mitsuji/mssql-simple/blob/master/.github/workflows/azure.yml)
は Azure Container Apps のジョブを実行し、システム割り当てまたはユーザー割り当てのマネージド ID
で、ゲートウェイのリダイレクトを経て、`EncryptMandatory` と `EncryptStrict` の両方でログインします。
クライアントシークレット、マネージド ID のエンドポイント、トークンのキャッシュは代わりのサーバーでテストしています。
ワークロード ID は、まだ AKS でテストしていません。
