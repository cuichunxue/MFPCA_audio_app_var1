############################################################
# アプリケーション自動テストスクリプト
# 各種テストデータでFPCA機能を検証
############################################################

# 必要なライブラリの読み込み確認
required_packages <- c("fda", "ggplot2", "dplyr")
missing_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]

if(length(missing_packages) > 0) {
  cat("警告: 以下のパッケージがインストールされていません:\n")
  cat(paste("  -", missing_packages, collapse = "\n"))
  cat("\n\nインストールを実行しますか? (この処理はスキップされます)\n")
  # install.packages(missing_packages)
} else {
  suppressPackageStartupMessages({
    library(fda)
    library(ggplot2)
    library(dplyr)
  })
}

# ========================================
# ヘルパー関数（app.Rから抽出）
# ========================================

validate_csv_data <- function(df) {
  errors <- c()

  if (ncol(df) < 2) {
    errors <- c(errors, "データは最低2列（時間列 + データ列1つ以上）が必要です")
  }

  if (!is.numeric(df[[1]])) {
    errors <- c(errors, "1列目（時間列）は数値である必要があります")
  }

  if (ncol(df) >= 2) {
    for (i in 2:ncol(df)) {
      if (!is.numeric(df[[i]])) {
        errors <- c(errors, paste0(i, "列目が数値ではありません"))
      }
    }
  }

  na_count <- sum(is.na(df))
  if (na_count > 0) {
    errors <- c(errors, paste0("欠損値が", na_count, "個あります"))
  }

  return(list(valid = length(errors) == 0, errors = errors))
}

perform_fpca <- function(time_points, data_matrix, n_basis = 20, n_components = 4,
                        lambda = NULL, smoothing = TRUE) {

  tryCatch({
    time_range <- range(time_points)

    if (smoothing) {
      basis_obj <- create.bspline.basis(rangeval = time_range,
                                       nbasis = n_basis,
                                       norder = 4)
    } else {
      basis_obj <- create.bspline.basis(rangeval = time_range,
                                       nbasis = min(n_basis * 2, length(time_points)),
                                       norder = 4)
    }

    if (smoothing && is.null(lambda)) {
      lambda <- 1e-6
    } else if (!smoothing) {
      lambda <- 0
    }

    if (lambda > 0) {
      fd_par <- fdPar(basis_obj, Lfdobj = 2, lambda = lambda)
      fd_obj <- smooth.basis(time_points, data_matrix, fd_par)$fd
    } else {
      fd_obj <- Data2fd(time_points, data_matrix, basis_obj)
    }

    pca_result <- pca.fd(fd_obj, nharm = n_components, centerfns = TRUE)

    list(
      success = TRUE,
      variance_prop = pca_result$varprop,
      cumulative_var = cumsum(pca_result$varprop),
      n_components = n_components
    )

  }, error = function(e) {
    list(success = FALSE, error = as.character(e))
  })
}

# ========================================
# テスト実行関数
# ========================================

test_pattern <- function(file_path, pattern_name, n_basis = 20, n_components = 4) {

  cat("\n")
  cat("="*70, "\n", sep = "")
  cat("テストパターン:", pattern_name, "\n")
  cat("="*70, "\n", sep = "")

  # ファイル読み込み
  result <- list(
    pattern = pattern_name,
    file = file_path,
    load_success = FALSE,
    validation_success = FALSE,
    fpca_success = FALSE,
    errors = c(),
    warnings = c(),
    metrics = list()
  )

  df <- tryCatch({
    read.csv(file_path, header = TRUE)
  }, error = function(e) {
    result$errors <<- c(result$errors, paste("ファイル読み込みエラー:", e$message))
    return(NULL)
  })

  if (is.null(df)) {
    cat("✗ ファイル読み込み失敗\n")
    return(result)
  }

  cat("✓ ファイル読み込み成功\n")
  result$load_success <- TRUE

  # データ情報
  cat(sprintf("  - サイクル数: %d\n", ncol(df) - 1))
  cat(sprintf("  - 時間点数: %d\n", nrow(df)))
  result$metrics$n_cycles <- ncol(df) - 1
  result$metrics$n_timepoints <- nrow(df)

  # データ検証
  validation <- validate_csv_data(df)

  if (!validation$valid) {
    cat("✗ データ検証失敗\n")
    for (err in validation$errors) {
      cat(sprintf("  - %s\n", err))
      result$errors <- c(result$errors, err)
    }
    return(result)
  }

  cat("✓ データ検証成功\n")
  result$validation_success <- TRUE

  # FPCAの実行
  time_col <- df[, 1]
  data_matrix <- as.matrix(df[, -1])

  # 基底数と主成分数の調整
  max_basis <- min(n_basis, nrow(df) - 4)
  max_components <- min(n_components, ncol(data_matrix), nrow(df) - 2)

  if (max_basis < 5) {
    result$warnings <- c(result$warnings, "時間点数が少なすぎます（基底数を調整）")
    max_basis <- max(5, max_basis)
  }

  if (max_components < 2) {
    result$warnings <- c(result$warnings, "主成分数が少なすぎます")
    max_components <- 2
  }

  cat(sprintf("  - 使用基底数: %d\n", max_basis))
  cat(sprintf("  - 使用主成分数: %d\n", max_components))

  # FPCA実行
  start_time <- Sys.time()

  fpca_result <- perform_fpca(
    time_points = time_col,
    data_matrix = data_matrix,
    n_basis = max_basis,
    n_components = max_components,
    lambda = 1e-6,
    smoothing = TRUE
  )

  end_time <- Sys.time()
  elapsed <- as.numeric(difftime(end_time, start_time, units = "secs"))

  if (!fpca_result$success) {
    cat("✗ FPCA実行失敗\n")
    cat(sprintf("  - エラー: %s\n", fpca_result$error))
    result$errors <- c(result$errors, fpca_result$error)
    return(result)
  }

  cat("✓ FPCA実行成功\n")
  cat(sprintf("  - 実行時間: %.3f 秒\n", elapsed))
  result$fpca_success <- TRUE
  result$metrics$elapsed_time <- elapsed

  # 分散説明率
  cumulative_var <- fpca_result$cumulative_var[max_components]
  cat(sprintf("  - 累積分散説明率: %.2f%%\n", cumulative_var * 100))
  result$metrics$cumulative_variance <- cumulative_var

  # 各主成分の分散説明率
  cat("  - 各主成分の寄与:\n")
  for (i in 1:max_components) {
    cat(sprintf("    PC%d: %.2f%%\n", i, fpca_result$variance_prop[i] * 100))
  }

  # 警告の表示
  if (length(result$warnings) > 0) {
    cat("\n警告:\n")
    for (warn in result$warnings) {
      cat(sprintf("  ⚠ %s\n", warn))
    }
  }

  # パフォーマンス評価
  if (elapsed > 10) {
    result$warnings <- c(result$warnings, "処理時間が長い（10秒以上）")
  }

  if (cumulative_var < 0.7) {
    result$warnings <- c(result$warnings, "累積分散説明率が低い（70%未満）")
  }

  return(result)
}

# ========================================
# メインテスト実行
# ========================================

cat("\n")
cat("###################################################################\n")
cat("# 一次元時系列データ解析アプリ - 自動テスト\n")
cat("###################################################################\n")

# テストファイルのリスト
test_files <- list(
  list(file = "test_data/pattern1_sinusoidal.csv",
       name = "正弦波ベース（標準）"),
  list(file = "test_data/pattern2_trend.csv",
       name = "トレンドありデータ"),
  list(file = "test_data/pattern3_noisy.csv",
       name = "ノイズが多いデータ"),
  list(file = "test_data/pattern4_outliers.csv",
       name = "異常値を含むデータ"),
  list(file = "test_data/pattern5_small.csv",
       name = "小規模データ"),
  list(file = "test_data/pattern6_large.csv",
       name = "大規模データ"),
  list(file = "test_data/pattern7_step.csv",
       name = "ステップ関数"),
  list(file = "test_data/pattern8_irregular_time.csv",
       name = "不規則時間間隔"),
  list(file = "test_data/pattern9_missing_values.csv",
       name = "欠損値を含むデータ（エラーテスト）"),
  list(file = "test_data/pattern10_very_short.csv",
       name = "極短データ（エッジケース）")
)

# テスト結果を保存
all_results <- list()

for (test in test_files) {
  result <- test_pattern(test$file, test$name)
  all_results[[test$name]] <- result
}

# ========================================
# 結果サマリー
# ========================================

cat("\n\n")
cat("###################################################################\n")
cat("# テスト結果サマリー\n")
cat("###################################################################\n\n")

# 成功/失敗の集計
success_count <- sum(sapply(all_results, function(r) r$fpca_success))
total_count <- length(all_results)

cat(sprintf("総テスト数: %d\n", total_count))
cat(sprintf("成功: %d\n", success_count))
cat(sprintf("失敗: %d\n", total_count - success_count))
cat(sprintf("成功率: %.1f%%\n\n", success_count / total_count * 100))

# 詳細結果テーブル
cat("詳細結果:\n")
cat(sprintf("%-35s %-8s %-8s %-10s\n", "パターン名", "読込", "検証", "FPCA"))
cat(strrep("-", 70), "\n")

for (name in names(all_results)) {
  r <- all_results[[name]]
  load_status <- if(r$load_success) "✓" else "✗"
  valid_status <- if(r$validation_success) "✓" else "✗"
  fpca_status <- if(r$fpca_success) "✓" else "✗"

  cat(sprintf("%-35s %-8s %-8s %-10s\n",
              substr(name, 1, 35), load_status, valid_status, fpca_status))
}

cat("\n")

# パフォーマンスサマリー
cat("パフォーマンスサマリー:\n")
cat(sprintf("%-35s %-15s %-15s %-15s\n", "パターン名", "サイクル数", "時間点数", "実行時間"))
cat(strrep("-", 80), "\n")

for (name in names(all_results)) {
  r <- all_results[[name]]
  if (r$fpca_success) {
    cat(sprintf("%-35s %-15d %-15d %.3f 秒\n",
                substr(name, 1, 35),
                r$metrics$n_cycles,
                r$metrics$n_timepoints,
                r$metrics$elapsed_time))
  }
}

cat("\n")

# エラーと警告のサマリー
cat("検出された問題:\n")
cat(strrep("-", 70), "\n")

has_issues <- FALSE

for (name in names(all_results)) {
  r <- all_results[[name]]

  if (length(r$errors) > 0) {
    has_issues <- TRUE
    cat(sprintf("\n[%s]\n", name))
    cat("エラー:\n")
    for (err in r$errors) {
      cat(sprintf("  ✗ %s\n", err))
    }
  }

  if (length(r$warnings) > 0) {
    has_issues <- TRUE
    if (length(r$errors) == 0) {
      cat(sprintf("\n[%s]\n", name))
    }
    cat("警告:\n")
    for (warn in r$warnings) {
      cat(sprintf("  ⚠ %s\n", warn))
    }
  }
}

if (!has_issues) {
  cat("\n問題は検出されませんでした。\n")
}

# ========================================
# 改善提案
# ========================================

cat("\n\n")
cat("###################################################################\n")
cat("# 改善提案\n")
cat("###################################################################\n\n")

improvements <- c()

# 欠損値チェック
has_missing_error <- any(sapply(all_results, function(r) {
  any(grepl("欠損値", r$errors))
}))

if (has_missing_error) {
  improvements <- c(improvements,
    "1. 欠損値の処理機能を追加\n   - 線形補間または除外オプション\n   - ユーザーに処理方法を選択させる")
}

# 小規模データ
has_small_data <- any(sapply(all_results, function(r) {
  r$fpca_success && r$metrics$n_timepoints < 30
}))

if (has_small_data) {
  improvements <- c(improvements,
    "2. 小規模データへの対応強化\n   - 自動的に基底数を調整\n   - 最小データ要件の明示")
}

# パフォーマンス
slow_patterns <- names(all_results)[sapply(all_results, function(r) {
  r$fpca_success && r$metrics$elapsed_time > 5
})]

if (length(slow_patterns) > 0) {
  improvements <- c(improvements,
    sprintf("3. 大規模データの処理速度改善\n   - 以下のパターンで5秒以上:\n     %s",
            paste("   -", slow_patterns, collapse = "\n")))
}

# 低い分散説明率
low_variance <- names(all_results)[sapply(all_results, function(r) {
  r$fpca_success && !is.null(r$metrics$cumulative_variance) &&
    r$metrics$cumulative_variance < 0.7
})]

if (length(low_variance) > 0) {
  improvements <- c(improvements,
    sprintf("4. 低分散説明率への対応\n   - 以下のパターンで70%%未満:\n     %s\n   - 主成分数の自動調整機能",
            paste("   -", low_variance, collapse = "\n")))
}

# その他の一般的な改善
improvements <- c(improvements,
  "5. ユーザビリティ向上\n   - パラメータの推奨値をツールチップで表示\n   - プログレスバーの追加",
  "6. エラーメッセージの改善\n   - より具体的で分かりやすいメッセージ\n   - 解決方法の提示",
  "7. データ前処理機能の追加\n   - 外れ値除去\n   - トレンド除去オプション",
  "8. バッチ処理機能\n   - 複数ファイルの一括処理\n   - 結果の比較機能"
)

for (i in seq_along(improvements)) {
  cat(improvements[i], "\n\n")
}

cat("###################################################################\n")
cat("テスト完了\n")
cat("###################################################################\n")

# 結果をRDSファイルに保存
saveRDS(all_results, "test_results.rds")
cat("\n結果を test_results.rds に保存しました\n")
