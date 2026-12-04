# Azure Container Apps でのテスト手順

Azure Container Apps のジョブから、マネージド ID で Azure SQL Database に接続するテストの設定手順です。
本番で想定している使い方（Container Apps 上の Web アプリ＋マネージド ID）と同じ経路を確認します。

[Azure SQL のテスト](azure-sql-testing.md)（GitHub のランナーから接続する）がすでに動いていることを前提にします。
そのときに作ったアプリ登録（OIDC）、GitHub 変数、データベースをそのまま使います。

## しくみ

ワークフローは [`.github/workflows/azure.yml`](../.github/workflows/azure.yml) です。

1. GitHub のランナーが OIDC で Azure にログインします。
2. 確認プログラム（[`mssql-simple-entra/app/Check.hs`](../mssql-simple-entra/app/Check.hs)）のイメージをランナー上でビルドし、GitHub Container Registry（ghcr.io）にプッシュします。
   - パッケージはリポジトリと同じく非公開です。
   - 依存ライブラリのビルド結果は GitHub Actions のキャッシュに保存するので、2 回目以降は速くなります。
3. Container Apps ジョブのイメージと環境変数を更新し、ジョブを起動します。
   - ghcr.io からイメージを取得するときのパスワードには、その実行の `GITHUB_TOKEN` を使います。
   - このトークンはワークフローの実行が終わると失効するので、長期間使えるトークン（PAT）を作る必要はありません。
4. ジョブの完了を待ち、コンソールログを Log Analytics から取得して表示します。

確認プログラムが確かめる内容は次のとおりです。

- マネージド ID（システム割り当て、またはユーザー割り当て）でトークンを取得できること
- ゲートウェイからリダイレクト（ENVCHANGE 20）が返り、リダイレクト先に接続し直せること
- 通常の暗号化（mandatory）と TDS 8.0 strict 暗号化の両方でログインでき、2 回目のログインでキャッシュしたトークンを使えること
- TDS 7.4 の型と nvarchar(max) を正しく読めること

ジョブの終了コードが 0 なら成功です。

## 事前に決める値

以降のコマンドでは、次の値を自分の環境に合わせて設定してください。

```bash
# Azure SQL のテストで使った値
SQL_RG=my-resource-group      # SQL サーバーのリソースグループ
SERVER=myserver
DB=mydb
APP_ID=<GitHub 用アプリ登録の appId>   # az ad app list --display-name mssql-simple-github --query [].appId -o tsv
REPO=mitsuji/mssql-simple       # ワークフローを実行するリポジトリ（フォークなら自分のもの）

# Container Apps 用に新しく作るもの
RG=mssql-simple-test          # Container Apps 一式を入れるリソースグループ（テスト専用を推奨）
LOCATION=japaneast
ENV=mssql-simple-env          # Container Apps 環境
JOB=mssql-simple-check        # Container Apps ジョブ（システム割り当て ID の名前にもなります）
MI=mssql-simple-mi            # ユーザー割り当てマネージド ID
```

## 1. リソースプロバイダーと CLI 拡張

初めて Container Apps を使うサブスクリプションでは、まず次を実行します。

```bash
az extension add --name containerapp --upgrade
az provider register --namespace Microsoft.App --wait
az provider register --namespace Microsoft.OperationalInsights --wait
```

## 2. リソースの作成

```bash
az group create -n "$RG" -l "$LOCATION"

# ユーザー割り当てマネージド ID
az identity create -n "$MI" -g "$RG"
MI_ID=$(az identity show -n "$MI" -g "$RG" --query id -o tsv)
MI_CLIENT_ID=$(az identity show -n "$MI" -g "$RG" --query clientId -o tsv)

# Container Apps 環境（Log Analytics ワークスペースも自動で作られます）
az containerapp env create -n "$ENV" -g "$RG" -l "$LOCATION"
```

次に、手動実行のジョブを作ります。

- 最初のイメージには Microsoft のサンプルを使います。ワークフローが実行のたびに、確認プログラムのイメージとレジストリの設定へ差し替えます。
- システム割り当て ID とユーザー割り当て ID の両方を付けます。

```bash
az containerapp job create -n "$JOB" -g "$RG" --environment "$ENV" \
  --trigger-type Manual --replica-timeout 600 --replica-retry-limit 0 \
  --parallelism 1 --replica-completion-count 1 \
  --image mcr.microsoft.com/k8se/quickstart-jobs:latest --cpu 0.25 --memory 0.5Gi \
  --mi-system-assigned --mi-user-assigned "$MI_ID"
```

## 3. GitHub 用アプリに権限を付ける

GitHub Actions は、Azure SQL のテストで作ったアプリ登録（`$APP_ID`）でログインします。
このアプリがジョブの更新と起動、ログの参照を行えるように、Container Apps 用のリソースグループに Contributor を付けます。

```bash
RG_ID=$(az group show -n "$RG" --query id -o tsv)
az role assignment create --assignee "$APP_ID" --role Contributor --scope "$RG_ID"
```

フェデレーション資格情報（`master` ブランチ用）は Azure SQL のテストで作ったものがそのまま使えます。

## 4. SQL サーバー側の設定

### Azure 内からの接続を許可

Container Apps（従量課金の環境）から出ていく通信の IP アドレスは固定されていません。
そのため、「Azure のサービスとリソースにこのサーバーへのアクセスを許可する」を有効にします。
これは 0.0.0.0 のルールを作るのと同じ設定です。

```bash
az sql server firewall-rule create -g "$SQL_RG" -s "$SERVER" -n AllowAllWindowsAzureIps \
  --start-ip-address 0.0.0.0 --end-ip-address 0.0.0.0
```

この設定では、他のテナントのものも含め Azure 内のすべての IP アドレスから接続を受け付けます。
ただし Entra 専用のサーバーなので、認証を通らない接続はできません。
気になる場合は、テストが終わったら「後片付け」の手順でルールを削除してください。

### 接続ポリシーの確認

```bash
az sql server conn-policy show -g "$SQL_RG" -s "$SERVER" --query connectionType -o tsv
```

`Default` または `Redirect` なら、Azure 内からの接続はリダイレクトになります。
`Proxy` の場合はリダイレクトが起きないので、ワークフローの `expect_redirect` をオフにして実行してください。

### データベースユーザーの作成

サーバーの Entra 管理者で、master ではなく対象のデータベースに接続し、2 つの ID のユーザーを作ります。
システム割り当て ID のユーザー名はジョブ名（`$JOB`）、ユーザー割り当て ID のユーザー名は ID 名（`$MI`）です。

```sql
CREATE USER [mssql-simple-check] FROM EXTERNAL PROVIDER;
CREATE USER [mssql-simple-mi] FROM EXTERNAL PROVIDER;
```

ロールの付与は不要です。

## 5. GitHub の変数を追加

Azure SQL のテストで登録した変数に、次の 3 つを追加します。

```bash
gh variable set AZURE_CONTAINERAPP_RESOURCE_GROUP --repo "$REPO" --body "$RG"
gh variable set AZURE_CONTAINERAPP_JOB            --repo "$REPO" --body "$JOB"
gh variable set AZURE_MI_CLIENT_ID                --repo "$REPO" --body "$MI_CLIENT_ID"
```

## 6. 実行

システム割り当て ID で実行するときは、次のコマンドを使います。

```bash
gh workflow run Azure --repo "$REPO" --ref master -f identity=system -f expect_redirect=true
```

ユーザー割り当て ID で実行するときは、次のコマンドを使います。

```bash
gh workflow run Azure --repo "$REPO" --ref master -f identity=user -f expect_redirect=true
```

同時に実行しても、ワークフロー側で 1 つずつ順番に実行されます。
初回は、イメージのビルドに 15〜20 分ほどかかります。依存ライブラリがキャッシュされる 2 回目以降は、数分で終わります。

成功したときのログは、次のようになります（「Show the console log」ステップ）。

```
identity: system-assigned (or other credential)
mandatory #1: mssql-simple-check	12.0.2000.8	encrypt_option: NULL	TDS 0x74000004
...
strict #2: ...
redirected by the gateway: True
OK
```

## うまくいかないとき

| 症状 | 原因と対処 |
|---|---|
| `az containerapp job ...` で `AuthorizationFailed` | 手順 3 のロール割り当てがまだ反映されていません。数分待ってから再実行してください。 |
| 「Build and push the image」で ghcr.io へのプッシュが `denied` になる | リポジトリの Settings → Actions → General → Workflow permissions が「Read repository contents」だけになっていても、このワークフローは `packages: write` を宣言しているので通常は問題ありません。組織のポリシーでパッケージの作成が禁止されていないか確認してください。 |
| ジョブが `Failed` になり、ログに `ImagePullBackOff` や `unauthorized` が出る | ghcr.io のパッケージ（Your profile → Packages → mssql-simple-entra-check → Package settings）で、ワークフローを実行するリポジトリに Actions からのアクセス権があるか確認してください。ワークフローが最初にプッシュしたパッケージなら、通常は自動で付いています。 |
| `managed identity: ... 400` または `identity not found` | ジョブに ID が割り当てられていません。ユーザー割り当て ID の場合は `AZURE_MI_CLIENT_ID` を確認してください。 |
| `Login failed for user '<token-identified principal>'`（18456） | 手順 4 のデータベースユーザーがありません。名前を間違えている可能性もあります。 |
| `Client with IP address ... is not allowed`（40615） | 手順 4 の「Azure 内からの接続を許可」をしていません。 |
| `FAIL: expected a redirect` | 接続ポリシーが `Proxy` です。`expect_redirect` をオフにするか、ポリシーを `Redirect` に変えてください。 |
| リダイレクト後の接続がタイムアウトする | リダイレクト先のポート（11000〜11999）への通信が遮断されています。VNet 統合や NSG を使っていないか確認してください。 |
| ログに `the console log did not reach Log Analytics yet` と出る | Log Analytics への反映が遅れています。成否はジョブの終了コードで判定しているので、結果には影響しません。ログはポータルのジョブ → 実行履歴 → ログで見られます。 |

## 費用の目安

- **GitHub Container Registry:** 非公開パッケージのストレージは無料枠（Free プランで 500MB）の範囲に収まります。イメージは 1 つ約 50MB です。実行のたびに新しいタグが増えるので、たまったら Packages の画面から古いバージョンを削除してください。
- **Container Apps ジョブ:** 実行している間だけ課金されます。1 回あたり 1 分未満です。
- **Log Analytics:** 取り込んだ量に応じて課金されます。今回の使い方ではごくわずかです。

ACR を使わないので、Azure 側で常にかかる固定費はほぼありません（Container Apps 環境自体は従量課金で、ジョブを実行していなければ課金されません）。

## 後片付け

```bash
az group delete -n "$RG" --yes          # ジョブ、環境、ID、Log Analytics をまとめて削除
az sql server firewall-rule delete -g "$SQL_RG" -s "$SERVER" -n AllowAllWindowsAzureIps
```

データベースのユーザーは、Entra 管理者で次の SQL を実行して削除します。

```sql
DROP USER [mssql-simple-check];
DROP USER [mssql-simple-mi];
```
