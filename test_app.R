############################################################
# アプリケーション自動テストスクリプト（改善版）
# 各種テストデータでFPCA機能を安定・高速・正確に検証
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
# 改善されたヘルパー関数
# ========================================

#' CSVデータの検証（改善版）
#' @param df データフレーム
#' @param allow_missing 欠損値を許可するかどうか
#' @return 検証結果リスト
validate_csv_data <- function(df, allow_missing = FALSE) {
  errors <- c()
  warnings <- c()

  # 最低2列（時間 + 1サイクル）が必要
  if (ncol(df) < 2) {
    errors <- c(errors, "データは最低2列（時間列 + データ列1つ以上）が必要です")
    return(list(valid = FALSE, errors = errors, warnings = warnings))
  }

  # 1列目（時間列）が数値であることを確認
  if (!is.numeric(df[[1]])) {
    errors <- c(errors, "1列目（時間列）は数値である必要があります")
  } else {
    # 時間の昇順チェック
    if (is.unsorted(df[[1]])) {
      warnings <- c(warnings, "時間列が昇順ではありません。自動的にソートします")
    }

    # 時間間隔の均一性チェック
    if (nrow(df) > 2) {
      time_diffs <- diff(df[[1]])
      if (mean(time_diffs) > 0) {
        cv_time <- sd(time_diffs) / mean(time_diffs)
        if (cv_time > 0.1) {
          warnings <- c(warnings, sprintf("時間間隔が不規則です（変動係数: %.2f）", cv_time))
        }
      }
    }
  }

  # 2列目以降が数値であることを確認
  for (i in 2:ncol(df)) {
    if (!is.numeric(df[[i]])) {
      errors <- c(errors, paste0(i, "列目が数値ではありません"))
    }
  }

  # 欠損値のチェック
  na_count <- sum(is.na(df))
  if (na_count > 0) {
    if (!allow_missing) {
      errors <- c(errors, paste0("欠損値が", na_count, "個あります"))
    } else {
      warnings <- c(warnings, paste0("欠損値が", na_count, "個検出されました。補間を実行します"))
    }
  }

  # データサイズの警告
  n_timepoints <- nrow(df)
  n_cycles <- ncol(df) - 1

  if (n_timepoints < 10) {
    warnings <- c(warnings, sprintf("時間点数が少ない（%d点）ため、分析精度が低下する可能性があります", n_timepoints))
  }

  if (n_cycles < 3) {
    warnings <- c(warnings, sprintf("サイクル数が少ない（%d個）ため、統計的信頼性が低下する可能性があります", n_cycles))
  }

  return(list(
    valid = length(errors) == 0,
    errors = errors,
    warnings = warnings,
    n_timepoints = n_timepoints,
    n_cycles = n_cycles
  ))
}

#' 欠損値の補間（改善版）
#' @param df データフレーム
#' @return 補間済みデータフレーム
interpolate_missing <- function(df) {
  df_filled <- df

  for (i in 2:ncol(df)) {
    col_data <- df[[i]]
    if (any(is.na(col_data))) {
      # 有効なデータがあるかチェック
      valid_idx <- which(!is.na(col_data))
      if (length(valid_idx) >= 2) {
        # 線形補間
        df_filled[[i]] <- approx(
          x = valid_idx,
          y = col_data[valid_idx],
          xout = seq_along(col_data),
          method = "linear",
          rule = 2  # 端点は最寄りの値で外挿
        )$y
      } else if (length(valid_idx) == 1) {
        # 1点しかない場合はその値で埋める
        df_filled[[i]] <- rep(col_data[valid_idx], length(col_data))
      } else {
        # 全てNAの場合は0で埋める
        df_filled[[i]] <- rep(0, length(col_data))
      }
    }
  }

  return(df_filled)
}

#' 推奨パラメータの計算
#' @param n_timepoints 時間点数
#' @param n_cycles サイクル数
#' @return 推奨パラメータリスト
calculate_recommended_params <- function(n_timepoints, n_cycles) {
  # 基底数: B-spline order 4を考慮し、時間点数に応じて調整
  # nbasis >= norder (4) が必要
  # 推奨: 時間点数の 20-50%
  recommended_basis <- max(5, min(30, floor(n_timepoints * 0.4)))

  # 主成分数: サイクル数と時間点数の両方を考慮
  max_possible_components <- min(n_cycles, n_timepoints - 2)
  recommended_components <- max(2, min(6, floor(max_possible_components * 0.3)))

  # 平滑化パラメータ
  if (n_timepoints < 30) {
    recommended_lambda <- 1e-8
  } else if (n_timepoints < 100) {
    recommended_lambda <- 1e-6
  } else {
    recommended_lambda <- 1e-5
  }

  return(list(
    basis = recommended_basis,
    components = recommended_components,
    lambda = recommended_lambda
  ))
}

#' FPCA実行（改善版 - 堅牢なパラメータ自動調整）
#' @param time_points 時間点ベクトル
#' @param data_matrix データ行列
#' @param n_basis 基底関数の数
#' @param n_components 主成分の数
#' @param lambda 平滑化パラメータ
#' @param smoothing 平滑化を適用するか
#' @return FPCA結果リスト
perform_fpca <- function(time_points, data_matrix, n_basis = 20, n_components = 4,
                        lambda = NULL, smoothing = TRUE) {

  tryCatch({
    n_timepoints <- length(time_points)
    n_cycles <- ncol(data_matrix)

    # データ行列が1列のみの場合は列ベクトルに変換
    if (is.null(dim(data_matrix))) {
      data_matrix <- matrix(data_matrix, ncol = 1)
      n_cycles <- 1
    }

    # ========================================
    # 堅牢なパラメータ自動調整
    # ========================================

    # B-spline の制約: nbasis >= norder (4)
    # かつ nbasis <= n_timepoints - 2 (フィッティングのため)
    norder <- 4
    min_basis <- norder
    max_basis <- max(min_basis, n_timepoints - 2)

    # 基底数の調整
    adjusted_basis <- n_basis
    if (adjusted_basis > max_basis) {
      adjusted_basis <- max_basis
    }
    if (adjusted_basis < min_basis) {
      adjusted_basis <- min_basis
    }

    # 主成分数の調整
    # nharm <= min(n_cycles, n_basis - 1, n_timepoints - 2)
    max_components <- min(n_cycles, adjusted_basis - 1, n_timepoints - 2)
    adjusted_components <- min(n_components, max_components)
    adjusted_components <- max(1, adjusted_components)  # 最低1

    # 時間範囲
    time_range <- range(time_points)

    # 時間範囲が同じ場合のエラー回避
    if (time_range[1] == time_range[2]) {
      time_range[2] <- time_range[1] + 1
    }

    # ========================================
    # B-スプライン基底の作成
    # ========================================
    basis_obj <- create.bspline.basis(
      rangeval = time_range,
      nbasis = adjusted_basis,
      norder = norder
    )

    # ========================================
    # 平滑化パラメータの設定
    # ========================================
    if (is.null(lambda)) {
      lambda <- 1e-6
    }

    if (!smoothing) {
      lambda <- 0
    }

    # ========================================
    # 関数データへの変換
    # ========================================
    if (lambda > 0) {
      fd_par <- fdPar(basis_obj, Lfdobj = 2, lambda = lambda)
      fd_obj <- smooth.basis(time_points, data_matrix, fd_par)$fd
    } else {
      fd_obj <- Data2fd(time_points, data_matrix, basis_obj)
    }

    # ========================================
    # PCAの実行
    # ========================================
    pca_result <- pca.fd(fd_obj, nharm = adjusted_components, centerfns = TRUE)

    # 主成分スコア
    pc_scores <- pca_result$scores
    if (is.null(dim(pc_scores))) {
      pc_scores <- matrix(pc_scores, ncol = 1)
    }
    colnames(pc_scores) <- paste0("PC", 1:adjusted_components)

    # 分散説明率
    variance_prop <- pca_result$varprop
    cumulative_var <- cumsum(variance_prop)

    # 平均関数
    mean_values <- eval.fd(time_points, pca_result$meanfd)

    # 主成分関数
    harmonics_values <- eval.fd(time_points, pca_result$harmonics)

    # 再構成データ
    reconstructed_values <- eval.fd(time_points, fd_obj)

    list(
      success = TRUE,
      pca_result = pca_result,
      pc_scores = pc_scores,
      variance_prop = variance_prop,
      cumulative_var = cumulative_var,
      mean_values = mean_values,
      harmonics_values = harmonics_values,
      reconstructed_values = reconstructed_values,
      fd_obj = fd_obj,
      time_points = time_points,
      adjusted_basis = adjusted_basis,
      adjusted_components = adjusted_components,
      n_timepoints = n_timepoints,
      n_cycles = n_cycles
    )

  }, error = function(e) {
    list(success = FALSE, error = as.character(e))
  })
}

# ========================================
# 改善されたテスト実行関数
# ========================================

test_pattern <- function(file_path, pattern_name, n_basis = 20, n_components = 4,
                        allow_missing = FALSE, verbose = TRUE) {

  if (verbose) {
    cat("\n")
    cat(strrep("=", 70), "\n", sep = "")
    cat("テストパターン:", pattern_name, "\n")
    cat(strrep("=", 70), "\n", sep = "")
  }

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

  # ========================================
  # ファイル読み込み
  # ========================================
  df <- tryCatch({
    read.csv(file_path, header = TRUE)
  }, error = function(e) {
    result$errors <<- c(result$errors, paste("ファイル読み込みエラー:", e$message))
    return(NULL)
  })

  if (is.null(df)) {
    if (verbose) cat("FAIL ファイル読み込み失敗\n")
    return(result)
  }

  if (verbose) cat("OK ファイル読み込み成功\n")
  result$load_success <- TRUE
  result$metrics$n_cycles <- ncol(df) - 1
  result$metrics$n_timepoints <- nrow(df)

  if (verbose) {
    cat(sprintf("  - サイクル数: %d\n", result$metrics$n_cycles))
    cat(sprintf("  - 時間点数: %d\n", result$metrics$n_timepoints))
  }

  # ========================================
  # データ検証
  # ========================================
  validation <- validate_csv_data(df, allow_missing = allow_missing)

  if (!validation$valid && !allow_missing) {
    if (verbose) {
      cat("FAIL データ検証失敗\n")
      for (err in validation$errors) {
        cat(sprintf("  - %s\n", err))
      }
    }
    result$errors <- c(result$errors, validation$errors)
    return(result)
  }

  if (verbose) cat("OK データ検証成功\n")
  result$validation_success <- TRUE
  result$warnings <- c(result$warnings, validation$warnings)

  # ========================================
  # 欠損値の補間（必要な場合）
  # ========================================
  if (allow_missing && sum(is.na(df)) > 0) {
    df <- interpolate_missing(df)
    if (verbose) cat("OK 欠損値を補間しました\n")
  }

  # 時間列のソート
  if (is.unsorted(df[[1]])) {
    df <- df[order(df[[1]]), ]
  }

  # ========================================
  # データ抽出
  # ========================================
  time_col <- df[, 1]
  data_matrix <- as.matrix(df[, -1, drop = FALSE])

  # ========================================
  # 推奨パラメータの計算
  # ========================================
  recommended <- calculate_recommended_params(nrow(df), ncol(df) - 1)

  # パラメータの調整
  use_basis <- min(n_basis, recommended$basis * 2)  # 上限を設定
  use_components <- min(n_components, recommended$components * 2)

  if (verbose) {
    cat(sprintf("  - 推奨基底数: %d (使用: %d)\n", recommended$basis, use_basis))
    cat(sprintf("  - 推奨主成分数: %d (使用: %d)\n", recommended$components, use_components))
  }

  # ========================================
  # FPCA実行
  # ========================================
  start_time <- Sys.time()

  fpca_result <- perform_fpca(
    time_points = time_col,
    data_matrix = data_matrix,
    n_basis = use_basis,
    n_components = use_components,
    lambda = recommended$lambda,
    smoothing = TRUE
  )

  end_time <- Sys.time()
  elapsed <- as.numeric(difftime(end_time, start_time, units = "secs"))

  if (!fpca_result$success) {
    if (verbose) {
      cat("FAIL FPCA実行失敗\n")
      cat(sprintf("  - エラー: %s\n", fpca_result$error))
    }
    result$errors <- c(result$errors, fpca_result$error)
    return(result)
  }

  if (verbose) {
    cat("OK FPCA実行成功\n")
    cat(sprintf("  - 調整済み基底数: %d\n", fpca_result$adjusted_basis))
    cat(sprintf("  - 調整済み主成分数: %d\n", fpca_result$adjusted_components))
    cat(sprintf("  - 実行時間: %.3f 秒\n", elapsed))
  }

  result$fpca_success <- TRUE
  result$metrics$elapsed_time <- elapsed
  result$metrics$adjusted_basis <- fpca_result$adjusted_basis
  result$metrics$adjusted_components <- fpca_result$adjusted_components

  # ========================================
  # 結果の検証
  # ========================================
  cumulative_var <- fpca_result$cumulative_var[fpca_result$adjusted_components]
  result$metrics$cumulative_variance <- cumulative_var

  if (verbose) {
    cat(sprintf("  - 累積分散説明率: %.2f%%\n", cumulative_var * 100))
    cat("  - 各主成分の寄与:\n")
    for (i in 1:fpca_result$adjusted_components) {
      cat(sprintf("    PC%d: %.2f%%\n", i, fpca_result$variance_prop[i] * 100))
    }
  }

  # ========================================
  # 品質チェック
  # ========================================
  if (elapsed > 10) {
    result$warnings <- c(result$warnings, "処理時間が長い（10秒以上）")
  }

  if (cumulative_var < 0.5) {
    result$warnings <- c(result$warnings, "累積分散説明率が低い（50%未満）")
  }

  # 警告の表示
  if (verbose && length(result$warnings) > 0) {
    cat("\n警告:\n")
    for (warn in result$warnings) {
      cat(sprintf("  ! %s\n", warn))
    }
  }

  return(result)
}

# ========================================
# メインテスト実行
# ========================================

run_all_tests <- function(verbose = TRUE) {
  if (verbose) {
    cat("\n")
    cat(strrep("#", 70), "\n")
    cat("# 一次元時系列データ解析アプリ - 自動テスト（改善版）\n")
    cat(strrep("#", 70), "\n")
  }

  # テストファイルのリスト
  test_files <- list(
    list(file = "test_data/pattern1_sinusoidal.csv",
         name = "正弦波ベース（標準）",
         allow_missing = FALSE),
    list(file = "test_data/pattern2_trend.csv",
         name = "トレンドありデータ",
         allow_missing = FALSE),
    list(file = "test_data/pattern3_noisy.csv",
         name = "ノイズが多いデータ",
         allow_missing = FALSE),
    list(file = "test_data/pattern4_outliers.csv",
         name = "異常値を含むデータ",
         allow_missing = FALSE),
    list(file = "test_data/pattern5_small.csv",
         name = "小規模データ",
         allow_missing = FALSE),
    list(file = "test_data/pattern6_large.csv",
         name = "大規模データ",
         allow_missing = FALSE),
    list(file = "test_data/pattern7_step.csv",
         name = "ステップ関数",
         allow_missing = FALSE),
    list(file = "test_data/pattern8_irregular_time.csv",
         name = "不規則時間間隔",
         allow_missing = FALSE),
    list(file = "test_data/pattern9_missing_values.csv",
         name = "欠損値を含むデータ（補間テスト）",
         allow_missing = TRUE),  # 欠損値補間を有効に
    list(file = "test_data/pattern10_very_short.csv",
         name = "極短データ（エッジケース）",
         allow_missing = FALSE)
  )

  all_results <- list()

  for (test in test_files) {
    result <- test_pattern(
      file_path = test$file,
      pattern_name = test$name,
      allow_missing = test$allow_missing,
      verbose = verbose
    )
    all_results[[test$name]] <- result
  }

  # ========================================
  # 結果サマリー
  # ========================================
  if (verbose) {
    cat("\n\n")
    cat(strrep("#", 70), "\n")
    cat("# テスト結果サマリー\n")
    cat(strrep("#", 70), "\n\n")

    success_count <- sum(sapply(all_results, function(r) r$fpca_success))
    total_count <- length(all_results)

    cat(sprintf("総テスト数: %d\n", total_count))
    cat(sprintf("成功: %d\n", success_count))
    cat(sprintf("失敗: %d\n", total_count - success_count))
    cat(sprintf("成功率: %.1f%%\n\n", success_count / total_count * 100))

    # 詳細結果テーブル
    cat("詳細結果:\n")
    cat(sprintf("%-40s %-6s %-6s %-6s\n", "パターン名", "読込", "検証", "FPCA"))
    cat(strrep("-", 70), "\n")

    for (name in names(all_results)) {
      r <- all_results[[name]]
      load_status <- if(r$load_success) "OK" else "FAIL"
      valid_status <- if(r$validation_success) "OK" else "FAIL"
      fpca_status <- if(r$fpca_success) "OK" else "FAIL"

      cat(sprintf("%-40s %-6s %-6s %-6s\n",
                  substr(name, 1, 40), load_status, valid_status, fpca_status))
    }

    cat("\n")

    # パフォーマンスサマリー
    cat("パフォーマンスサマリー:\n")
    cat(sprintf("%-40s %-10s %-10s %-10s %-10s\n",
                "パターン名", "サイクル", "時間点", "実行時間", "累積分散"))
    cat(strrep("-", 90), "\n")

    for (name in names(all_results)) {
      r <- all_results[[name]]
      if (r$fpca_success) {
        cat(sprintf("%-40s %-10d %-10d %.3f 秒    %.1f%%\n",
                    substr(name, 1, 40),
                    r$metrics$n_cycles,
                    r$metrics$n_timepoints,
                    r$metrics$elapsed_time,
                    r$metrics$cumulative_variance * 100))
      }
    }

    cat("\n")

    # エラーと警告のサマリー
    cat("検出された問題:\n")
    cat(strrep("-", 70), "\n")

    has_issues <- FALSE

    for (name in names(all_results)) {
      r <- all_results[[name]]

      if (length(r$errors) > 0 || length(r$warnings) > 0) {
        has_issues <- TRUE
        cat(sprintf("\n[%s]\n", name))

        if (length(r$errors) > 0) {
          cat("エラー:\n")
          for (err in r$errors) {
            cat(sprintf("  FAIL %s\n", err))
          }
        }

        if (length(r$warnings) > 0) {
          cat("警告:\n")
          for (warn in r$warnings) {
            cat(sprintf("  ! %s\n", warn))
          }
        }
      }
    }

    if (!has_issues) {
      cat("\n問題は検出されませんでした。\n")
    }
  }

  return(all_results)
}

# テスト実行
if (!interactive()) {
  cat("テストを実行します...\n")
}

all_results <- run_all_tests(verbose = TRUE)

# 結果をRDSファイルに保存
saveRDS(all_results, "test_results.rds")
cat("\n結果を test_results.rds に保存しました\n")

# ========================================
# 総合評価
# ========================================
cat("\n")
cat(strrep("#", 70), "\n")
cat("# 総合評価\n")
cat(strrep("#", 70), "\n\n")

success_count <- sum(sapply(all_results, function(r) r$fpca_success))
total_count <- length(all_results)
success_rate <- success_count / total_count * 100

if (success_rate == 100) {
  cat("評価: 全テストが成功しました\n")
  cat("ステータス: 安定\n")
} else if (success_rate >= 80) {
  cat(sprintf("評価: %d/%d テストが成功（%.1f%%）\n", success_count, total_count, success_rate))
  cat("ステータス: 概ね安定（一部エッジケースで問題あり）\n")
} else {
  cat(sprintf("評価: %d/%d テストが成功（%.1f%%）\n", success_count, total_count, success_rate))
  cat("ステータス: 改善が必要\n")
}

# 平均処理時間
successful_times <- sapply(all_results, function(r) {
  if (r$fpca_success) r$metrics$elapsed_time else NA
})
avg_time <- mean(successful_times, na.rm = TRUE)
max_time <- max(successful_times, na.rm = TRUE)

cat(sprintf("\n処理速度:\n"))
cat(sprintf("  - 平均実行時間: %.3f 秒\n", avg_time))
cat(sprintf("  - 最大実行時間: %.3f 秒\n", max_time))

if (max_time < 1) {
  cat("  - 評価: 高速\n")
} else if (max_time < 5) {
  cat("  - 評価: 良好\n")
} else {
  cat("  - 評価: 改善の余地あり\n")
}

cat("\n")
cat(strrep("#", 70), "\n")
cat("テスト完了\n")
cat(strrep("#", 70), "\n")
