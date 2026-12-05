# Azure SQL Database でのテスト手順

GitHub Actions から、Entra 専用の Azure SQL Database に対して
`mssql-simple-entra-azure` テストを実行するための設定手順です。

## しくみ

ワークフローは [`.github/workflows/azure-sql.yml`](../.github/workflows/azure-sql.yml) です。

1. GitHub のランナーが OIDC で Azure にログインします。クライアントシークレットは要りません。
2. ランナーの IP アドレス向けに、一時的なファイアウォールルール `gh-<run id>-<attempt>` を作ります。
3. `az account get-access-token` で取ったトークンを使い、FedAuth でログインします（`azureCli`）。
4. テストを実行します。
5. 成否にかかわらず、ファイアウォールルールを削除します。以前の実行が中断して残った `gh-*` ルールも削除します。

テストする内容は次のとおりです。

- Entra トークンでのログイン、ログインユーザー名の取得
- TDS 7.4 のネゴシエーション
- セッション全体の暗号化
- トークンのキャッシュ
- 不正なトークンが `AuthError` になること
- 公開証明書の検証、および別ホスト名の証明書を拒否すること
- TDS 8.0 strict 暗号化
- 7.4 の型、nvarchar(max) パラメータ、トランザクション、エラーのあとも接続を使い続けられること
- ReadOnly intent での接続

## 事前に決める値

以降のコマンドでは、次の値を自分の環境に合わせて設定してください。

```bash
RG=my-resource-group          # SQL サーバーのリソースグループ
SERVER=myserver               # 論理サーバー名（myserver.database.windows.net の myserver）
DB=mydb                       # データベース名
REPO=mitsuji/mssql-simple       # ワークフローを実行するリポジトリ（フォークなら自分のもの）
APP_NAME=mssql-simple-github  # 作成するアプリ登録の名前
```

`az login` 済みで、次の権限を持つアカウントで実行してください。

- アプリを登録する権限
- SQL サーバーに対する Owner、または User Access Administrator

## 1. アプリ登録とフェデレーション資格情報（OIDC）

```bash
APP_ID=$(az ad app create --display-name "$APP_NAME" --query appId -o tsv)
az ad sp create --id "$APP_ID"
TENANT_ID=$(az account show --query tenantId -o tsv)
SUBSCRIPTION_ID=$(az account show --query id -o tsv)
echo "$APP_ID $TENANT_ID $SUBSCRIPTION_ID"
```

ワークフローを実行するブランチごとに、フェデレーション資格情報を追加します。
`subject` はブランチ名と完全一致させる必要があります。

```bash
for BR in master; do
  az ad app federated-credential create --id "$APP_ID" --parameters "{
    \"name\": \"github-$(echo $BR | tr / -)\",
    \"issuer\": \"https://token.actions.githubusercontent.com\",
    \"subject\": \"repo:$REPO:ref:refs/heads/$BR\",
    \"audiences\": [\"api://AzureADTokenExchange\"]
  }"
done
```

## 2. ファイアウォールルールを操作する権限

このロールの範囲は、対象の SQL サーバーだけに絞ります。

```bash
SERVER_ID=$(az sql server show -g "$RG" -n "$SERVER" --query id -o tsv)
az role assignment create --assignee "$APP_ID" --role "SQL Server Contributor" --scope "$SERVER_ID"
```

## 3. データベースユーザーの作成

サーバーの Entra 管理者でデータベースに接続し、`$APP_NAME` と同じ名前のユーザーを作ります。
接続方法は、ポータルの「クエリ エディター」、Azure Data Studio、`sqlcmd -G` などどれでも構いません。
master ではなく、対象のデータベースで実行してください。

```sql
CREATE USER [mssql-simple-github] FROM EXTERNAL PROVIDER;
```

テストは一時テーブルとシステム関数しか使わないので、ロールの付与は不要です。

## 4. GitHub の変数を登録

```bash
gh variable set AZURE_CLIENT_ID       --repo "$REPO" --body "$APP_ID"
gh variable set AZURE_TENANT_ID       --repo "$REPO" --body "$TENANT_ID"
gh variable set AZURE_SUBSCRIPTION_ID --repo "$REPO" --body "$SUBSCRIPTION_ID"
gh variable set AZURE_RESOURCE_GROUP  --repo "$REPO" --body "$RG"
gh variable set MSSQL_HOST            --repo "$REPO" --body "$SERVER.database.windows.net"
gh variable set MSSQL_DATABASE        --repo "$REPO" --body "$DB"
```

ブラウザで登録する場合は、リポジトリの Settings → Secrets and variables → Actions → Variables で設定します。
シークレットは不要です。

## 5. 実行

```bash
gh workflow run "Azure SQL" --repo "$REPO" --ref master
```

```bash
gh run list --repo "$REPO" --workflow "Azure SQL" --limit 1
```

GitHub の画面からも、Actions → Azure SQL → Run workflow で実行できます。

- **画面に出てこない場合:** デフォルトブランチ（`scratch`）にワークフローがないため、画面に表示されないことがあります。その場合は上の `gh` コマンドで実行してください。
- **プッシュごとに実行したい場合:** リポジトリ変数 `AZURE_SQL_ON_PUSH` を `true` にします。

## うまくいかないとき

| 症状 | 原因と対処 |
|---|---|
| azure/login で `AADSTS70021: No matching federated identity record` | フェデレーション資格情報の `subject` が実行したブランチと一致していません（手順 1）。 |
| firewall-rule create で `AuthorizationFailed` | 手順 2 のロール割り当てがまだ反映されていません。数分待ってから再実行してください。 |
| `Login failed for user '<token-identified principal>'`（18456） | データベースユーザーがありません。作成するデータベースを間違えている可能性もあります（手順 3）。 |
| `Client with IP address ... is not allowed`（40615） | ファイアウォールルールの反映が遅れています。再実行してください。 |
| 最初の接続が 40613 で失敗する | サーバーレスのデータベースが一時停止から再開中です。テストは 15 秒間隔で最大 8 回再試行します。 |
| strict 暗号化のテストだけ失敗する | strict（TDS 8.0）の実装の問題の可能性があります。ログを共有してください。 |

## 補足：接続ポリシーとリダイレクト

Azure の外（GitHub のランナー）からの接続は、既定の接続ポリシーではプロキシ経由になります。
そのため、ゲートウェイからのリダイレクト（ENVCHANGE 20）はこのワークフローでは確認できません。

リダイレクトの確認には、次のどちらかを使います。

- **Container Apps から接続する:** [`.github/workflows/azure.yml`](../.github/workflows/azure.yml) を使います。マネージド ID で、Azure 内から接続するワークフローです。Azure 内からの接続では、既定でリダイレクトになります。
- **接続ポリシーを Redirect にする:** サーバーの接続ポリシーを Redirect に変え、ポート 11000–11999 への外向き通信を許可します。

## 後片付け

```bash
az ad app delete --id "$APP_ID"   # サービスプリンシパルとロール割り当ても無効になります
```

データベースのユーザーは、Entra 管理者で次の SQL を実行して削除します。

```sql
DROP USER [mssql-simple-github];
```
