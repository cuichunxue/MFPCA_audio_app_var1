# 必要な環境とパッケージ

このドキュメントでは、一次元時系列データ解析アプリケーションを実行するために必要な環境とパッケージについて説明します。

## システム要件

### オペレーティングシステム
- Windows 10/11
- macOS 10.14以降
- Linux（Ubuntu 20.04以降推奨）

### ハードウェア要件

#### 最小要件
- CPU: 2コア以上
- メモリ: 4GB以上
- ストレージ: 500MB以上の空き容量

#### 推奨要件
- CPU: 4コア以上
- メモリ: 8GB以上
- ストレージ: 2GB以上の空き容量

## R環境

### Rバージョン

**必須**: R >= 4.0.0

**推奨**: R >= 4.2.0

### Rのインストール

#### Windows
1. [CRAN](https://cran.r-project.org/bin/windows/base/)からインストーラーをダウンロード
2. インストーラーを実行してインストール

#### macOS
1. [CRAN](https://cran.r-project.org/bin/macosx/)からインストーラーをダウンロード
2. インストーラーを実行してインストール

#### Linux (Ubuntu/Debian)
```bash
sudo apt-get update
sudo apt-get install r-base r-base-dev
```

## 必要なRパッケージ

### 必須パッケージ

以下のパッケージをインストールする必要があります：

| パッケージ名 | バージョン | 用途 |
|-------------|-----------|------|
| shiny | >= 1.7.0 | Webアプリケーションフレームワーク |
| shinydashboard | >= 0.7.2 | ダッシュボードUI |
| fda | >= 6.0.0 | 関数型データ解析 |
| ggplot2 | >= 3.4.0 | データ可視化 |
| dplyr | >= 1.1.0 | データ操作 |
| tidyr | >= 1.3.0 | データ整形 |
| plotly | >= 4.10.0 | インタラクティブプロット |
| DT | >= 0.27 | データテーブル表示 |

### パッケージのインストール方法

#### 方法1: 一括インストール（推奨）

Rコンソールで以下を実行：

```r
# 必要なパッケージのリスト
packages <- c(
  "shiny",
  "shinydashboard",
  "fda",
  "ggplot2",
  "dplyr",
  "tidyr",
  "plotly",
  "DT"
)

# インストール済みかチェックして、未インストールのものだけインストール
new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) {
  install.packages(new_packages, dependencies = TRUE)
}

# インストール確認
sapply(packages, function(pkg) {
  if (require(pkg, character.only = TRUE)) {
    cat(sprintf("✓ %s がインストールされています\n", pkg))
  } else {
    cat(sprintf("✗ %s のインストールに失敗しました\n", pkg))
  }
})
```

#### 方法2: 個別インストール

```r
install.packages("shiny")
install.packages("shinydashboard")
install.packages("fda")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")
install.packages("plotly")
install.packages("DT")
```

### 依存パッケージ

上記のパッケージをインストールすると、以下の依存パッケージも自動的にインストールされます：

- Matrix
- splines
- lattice
- MASS
- mgcv
- nlme
- survival
- tibble
- scales
- その他

## インストールスクリプト

プロジェクトにはインストールスクリプト `install_packages.R` が含まれています（オプション）：

```r
# install_packages.R
cat("=== R パッケージインストールスクリプト ===\n\n")

# 必要なパッケージのリスト
packages <- c(
  "shiny",
  "shinydashboard",
  "fda",
  "ggplot2",
  "dplyr",
  "tidyr",
  "plotly",
  "DT"
)

cat("インストールするパッケージ:\n")
cat(paste("  -", packages, collapse = "\n"))
cat("\n\n")

# CRANミラーの設定
options(repos = c(CRAN = "https://cloud.r-project.org"))

# インストール
cat("パッケージをインストールしています...\n\n")

for (pkg in packages) {
  cat(sprintf("Installing %s...", pkg))

  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE, quiet = FALSE)

    if (require(pkg, character.only = TRUE, quietly = TRUE)) {
      cat(" ✓\n")
    } else {
      cat(" ✗ (インストール失敗)\n")
    }
  } else {
    cat(" ✓ (既にインストール済み)\n")
  }
}

cat("\n=== インストール完了 ===\n")
```

使用方法：
```r
source("install_packages.R")
```

## トラブルシューティング

### パッケージのインストールエラー

#### エラー: コンパイラが見つからない

**Windows**:
- [Rtools](https://cran.r-project.org/bin/windows/Rtools/)をインストール

**macOS**:
```bash
xcode-select --install
```

**Linux**:
```bash
sudo apt-get install build-essential
```

#### エラー: 依存ライブラリが見つからない

**Linux（Ubuntu/Debian）の場合**:
```bash
sudo apt-get install libcurl4-openssl-dev
sudo apt-get install libssl-dev
sudo apt-get install libxml2-dev
sudo apt-get install libfontconfig1-dev
sudo apt-get install libharfbuzz-dev
sudo apt-get install libfribidi-dev
```

#### エラー: 権限がない

**Windows/macOS**:
- 管理者権限でRを起動

**Linux**:
```r
# ユーザーディレクトリにインストール
install.packages("パッケージ名", lib = "~/R/library")
```

### パッケージのバージョン確認

インストールされているパッケージのバージョンを確認：

```r
# 特定のパッケージのバージョン確認
packageVersion("shiny")

# すべての必要なパッケージのバージョン確認
packages <- c("shiny", "shinydashboard", "fda", "ggplot2", "dplyr", "tidyr", "plotly", "DT")

for (pkg in packages) {
  if (require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat(sprintf("%s: %s\n", pkg, packageVersion(pkg)))
  } else {
    cat(sprintf("%s: インストールされていません\n", pkg))
  }
}
```

### パッケージの更新

```r
# すべてのパッケージを更新
update.packages(ask = FALSE)

# 特定のパッケージを更新
update.packages("shiny", ask = FALSE)
```

## RStudio（オプション）

### RStudioのインストール

Shinyアプリの開発と実行には、RStudioの使用を強く推奨します。

**ダウンロード**: [RStudio Desktop（無料版）](https://posit.co/download/rstudio-desktop/)

### RStudioの利点

- Shinyアプリの実行ボタン
- デバッグツール
- パッケージ管理UI
- プロジェクト管理機能
- コード補完

## 動作確認

すべてのパッケージが正しくインストールされたか確認：

```r
# 動作確認スクリプト
cat("=== 動作確認 ===\n\n")

# Rバージョン確認
cat(sprintf("Rバージョン: %s\n\n", R.version.string))

# パッケージ読み込みテスト
packages <- c("shiny", "shinydashboard", "fda", "ggplot2", "dplyr", "tidyr", "plotly", "DT")

all_ok <- TRUE

for (pkg in packages) {
  status <- tryCatch({
    library(pkg, character.only = TRUE, quietly = TRUE)
    sprintf("✓ %s (v%s)", pkg, packageVersion(pkg))
  }, error = function(e) {
    all_ok <<- FALSE
    sprintf("✗ %s (エラー)", pkg)
  })
  cat(status, "\n")
}

cat("\n")
if (all_ok) {
  cat("すべてのパッケージが正常に読み込まれました。\n")
  cat("アプリケーションを起動できます。\n")
} else {
  cat("一部のパッケージが読み込めませんでした。\n")
  cat("エラーメッセージを確認して、パッケージを再インストールしてください。\n")
}
```

## その他の推奨事項

### メモリ設定

大規模データを扱う場合は、Rのメモリ制限を増やすことを推奨：

```r
# メモリ制限の確認
memory.limit()

# メモリ制限の増加（Windows）
memory.limit(size = 16000)  # 16GB
```

### 並列処理（オプション）

大規模データの処理を高速化する場合：

```r
install.packages("parallel")
install.packages("foreach")
install.packages("doParallel")
```

## サポート

インストールに問題がある場合は、以下を確認してください：

1. Rのバージョンが4.0.0以上か
2. インターネット接続が正常か
3. CRANミラーが正しく設定されているか
4. 十分なディスク容量があるか

それでも解決しない場合は、GitHubのIssuesに報告してください。

## 環境情報の取得

問題報告時には、以下のコマンドで環境情報を取得してください：

```r
# 環境情報の取得
sessionInfo()
```

この情報をIssueに含めると、問題解決が早くなります。
