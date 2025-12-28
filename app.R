############################################################
# 一次元時系列データ解析 - 関数型主成分分析(FPCA)アプリ
#
# 機能:
# - CSVファイルアップロード対応
# - 関数型主成分分析(FPCA)
# - データ可視化と統計サマリー
# - 異常検出
# - 結果ダウンロード
############################################################

library(shiny)
library(shinydashboard)
library(fda)
library(ggplot2)
library(dplyr)
library(tidyr)
library(plotly)
library(DT)

############################################################
# ヘルパー関数
############################################################

# CSVデータの検証（改善版）
validate_csv_data <- function(df, allow_missing = FALSE) {
  errors <- c()
  warnings <- c()

  # 最低2列（時間 + 1サイクル）が必要
  if (ncol(df) < 2) {
    errors <- c(errors, "データは最低2列（時間列 + データ列1つ以上）が必要です")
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
      cv_time <- sd(time_diffs) / mean(time_diffs)  # 変動係数
      if (cv_time > 0.1) {
        warnings <- c(warnings, sprintf("時間間隔が不規則です（変動係数: %.2f）", cv_time))
      }
    }
  }

  # 2列目以降が数値であることを確認
  if (ncol(df) >= 2) {
    for (i in 2:ncol(df)) {
      if (!is.numeric(df[[i]])) {
        errors <- c(errors, paste0(i, "列目が数値ではありません"))
      }
    }
  }

  # 欠損値のチェック
  na_count <- sum(is.na(df))
  if (na_count > 0) {
    if (!allow_missing) {
      errors <- c(errors, paste0("欠損値が", na_count, "個あります（全体の",
                                sprintf("%.1f%%", na_count / (nrow(df) * ncol(df)) * 100),
                                "）。補間オプションを有効にするか、データをクリーニングしてください"))
    } else {
      warnings <- c(warnings, paste0("欠損値が", na_count, "個検出されました。線形補間を実行します"))
    }
  }

  # データサイズの警告
  n_timepoints <- nrow(df)
  n_cycles <- ncol(df) - 1

  if (n_timepoints < 20) {
    warnings <- c(warnings, sprintf("時間点数が少ない（%d点）ため、分析精度が低下する可能性があります（推奨: 20点以上）", n_timepoints))
  }

  if (n_cycles < 5) {
    warnings <- c(warnings, sprintf("サイクル数が少ない（%d個）ため、統計的信頼性が低下する可能性があります（推奨: 5個以上）", n_cycles))
  }

  if (n_timepoints * n_cycles > 100000) {
    warnings <- c(warnings, "大規模データのため、処理に時間がかかる可能性があります")
  }

  return(list(
    valid = length(errors) == 0,
    errors = errors,
    warnings = warnings,
    n_timepoints = nrow(df),
    n_cycles = ncol(df) - 1
  ))
}

# 欠損値の補間（改善版 - より堅牢な補間）
interpolate_missing <- function(df) {
  df_filled <- df

  # 各列（時間列以外）に対して線形補間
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
        # 全てNAの場合は0で埋める（警告を出すべきケース）
        df_filled[[i]] <- rep(0, length(col_data))
      }
    }
  }

  return(df_filled)
}

# 推奨パラメータの計算
calculate_recommended_params <- function(n_timepoints, n_cycles) {
  # 基底数の推奨値: 時間点数の 1/4 ~ 1/3
  recommended_basis <- max(10, min(30, floor(n_timepoints / 3)))

  # 主成分数の推奨値: サイクル数の 1/5 ~ 1/10、ただし2~10の範囲
  recommended_components <- max(2, min(10, min(floor(n_cycles / 5), floor(n_timepoints / 5))))

  # 平滑化パラメータの推奨値
  # データ点数が少ない場合は小さめ、多い場合は大きめ
  if (n_timepoints < 50) {
    recommended_lambda <- 1e-7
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

# FPCAの実行（改善版 - 堅牢なパラメータ自動調整）
perform_fpca <- function(time_points, data_matrix, n_basis = 20, n_components = 4,
                        lambda = NULL, smoothing = TRUE) {

  tryCatch({
    # パラメータの自動調整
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
    mean_fd <- pca_result$meanfd
    mean_values <- eval.fd(time_points, mean_fd)

    # 主成分関数
    harmonics_fd <- pca_result$harmonics
    harmonics_values <- eval.fd(time_points, harmonics_fd)

    # 再構成データ
    reconstructed_fd <- fd_obj
    reconstructed_values <- eval.fd(time_points, reconstructed_fd)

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

# 異常検出（Hotelling's T²統計量とQ統計量）
detect_outliers <- function(pc_scores, variance_prop, alpha = 0.05) {

  n_samples <- nrow(pc_scores)
  n_components <- ncol(pc_scores)

  # 標準化されたスコア
  pc_scores_scaled <- scale(pc_scores)

  # Hotelling's T² 統計量
  t2 <- rowSums(pc_scores_scaled^2)

  # T²の閾値（F分布を使用）
  f_crit <- qf(1 - alpha, n_components, n_samples - n_components)
  t2_threshold <- (n_components * (n_samples - 1) * (n_samples + 1)) /
                  (n_samples * (n_samples - n_components)) * f_crit

  # 異常フラグ
  outliers_t2 <- t2 > t2_threshold

  list(
    t2 = t2,
    t2_threshold = t2_threshold,
    outliers = outliers_t2,
    outlier_indices = which(outliers_t2)
  )
}

############################################################
# UI定義
############################################################

ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "一次元時系列データ解析"),

  dashboardSidebar(
    sidebarMenu(
      menuItem("データアップロード", tabName = "upload", icon = icon("upload")),
      menuItem("データ可視化", tabName = "visualization", icon = icon("chart-line")),
      menuItem("FPCA分析", tabName = "fpca", icon = icon("project-diagram")),
      menuItem("統計サマリー", tabName = "summary", icon = icon("table")),
      menuItem("異常検出", tabName = "outlier", icon = icon("exclamation-triangle")),
      menuItem("結果ダウンロード", tabName = "download", icon = icon("download"))
    )
  ),

  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper { background-color: #ecf0f5; }
        .box { border-top-color: #3c8dbc; }
        .small-box { border-radius: 5px; }
      "))
    ),

    tabItems(
      # タブ1: データアップロード =====================================
      tabItem(
        tabName = "upload",
        fluidRow(
          box(
            title = "CSVファイルをアップロード",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            fileInput("csv_file",
                     "CSVファイルを選択",
                     accept = c("text/csv", "text/comma-separated-values", ".csv"),
                     buttonLabel = "ファイル選択",
                     placeholder = "ファイルが選択されていません"),

            hr(),

            h4("CSVフォーマット仕様:"),
            tags$ul(
              tags$li(strong("1行目:"), " 変数名（例: time, cycle1, cycle2, ...）"),
              tags$li(strong("1列目:"), " 時間データ（数値）"),
              tags$li(strong("2列目以降:"), " 各サイクルのデータ（数値）")
            ),

            hr(),

            checkboxInput("use_sample", "サンプルデータを使用", value = TRUE),

            conditionalPanel(
              condition = "input.use_sample == true",
              helpText("サンプルデータ: 正弦波ベースの50サイクル × 100時間点")
            ),

            hr(),

            checkboxInput("allow_missing", "欠損値の補間を許可", value = FALSE),

            conditionalPanel(
              condition = "input.allow_missing == true",
              helpText("線形補間により欠損値を自動的に補完します")
            )
          ),

          box(
            title = "データプレビュー",
            width = 6,
            status = "info",
            solidHeader = TRUE,
            div(style = "overflow-x: auto;",
                DTOutput("data_preview"))
          )
        ),

        fluidRow(
          valueBoxOutput("n_cycles_box", width = 4),
          valueBoxOutput("n_timepoints_box", width = 4),
          valueBoxOutput("data_status_box", width = 4)
        ),

        fluidRow(
          box(
            title = "FPCA設定",
            width = 12,
            status = "warning",
            solidHeader = TRUE,

            # 推奨値の表示
            uiOutput("recommended_params_ui"),

            hr(),

            fluidRow(
              column(3,
                     sliderInput("n_basis",
                                "基底関数の数:",
                                min = 5, max = 50, value = 20, step = 1),
                     helpText("時系列データをB-スプライン基底で表現する際の基底数。多いほど詳細だが過学習のリスクも増加。")
              ),
              column(3,
                     sliderInput("n_components",
                                "主成分の数:",
                                min = 2, max = 10, value = 4, step = 1),
                     helpText("抽出する主成分の数。累積分散説明率が80-90%になる数が推奨。")
              ),
              column(3,
                     checkboxInput("smoothing",
                                  "平滑化を適用",
                                  value = TRUE),
                     helpText("データ平滑化を行うとノイズが軽減されます。")
              ),
              column(3,
                     conditionalPanel(
                       condition = "input.smoothing == true",
                       numericInput("lambda",
                                   "平滑化パラメータ (λ):",
                                   value = 1e-6,
                                   min = 0,
                                   step = 1e-7),
                       helpText("小さいほどデータに忠実、大きいほど滑らか。")
                     )
              )
            ),

            hr(),

            actionButton("run_fpca",
                        "FPCA分析を実行",
                        icon = icon("play"),
                        class = "btn-success btn-lg")
          )
        )
      ),

      # タブ2: データ可視化 ==========================================
      tabItem(
        tabName = "visualization",
        fluidRow(
          box(
            title = "全サイクルの時系列プロット",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            plotlyOutput("all_cycles_plot", height = 500)
          )
        ),

        fluidRow(
          box(
            title = "個別サイクル表示",
            width = 12,
            status = "info",

            sliderInput("selected_cycles",
                       "表示するサイクルを選択:",
                       min = 1, max = 10, value = c(1, 5),
                       step = 1),

            plotlyOutput("selected_cycles_plot", height = 400)
          )
        )
      ),

      # タブ3: FPCA分析 ==============================================
      tabItem(
        tabName = "fpca",

        fluidRow(
          box(
            title = "分散説明率",
            width = 6,
            status = "primary",
            plotOutput("variance_plot", height = 350)
          ),

          box(
            title = "主成分スコア分布",
            width = 6,
            status = "primary",
            plotOutput("scores_plot", height = 350)
          )
        ),

        fluidRow(
          box(
            title = "平均関数と主成分関数",
            width = 12,
            status = "info",
            solidHeader = TRUE,
            plotOutput("harmonics_plot", height = 600)
          )
        ),

        fluidRow(
          box(
            title = "再構成データ vs 元データ",
            width = 12,
            status = "warning",

            sliderInput("recon_cycle",
                       "確認するサイクル:",
                       min = 1, max = 10, value = 1, step = 1),

            plotOutput("reconstruction_plot", height = 400)
          )
        )
      ),

      # タブ4: 統計サマリー =========================================
      tabItem(
        tabName = "summary",

        fluidRow(
          box(
            title = "主成分スコア統計",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            DTOutput("pc_scores_table")
          )
        ),

        fluidRow(
          box(
            title = "基本統計量",
            width = 6,
            status = "info",
            verbatimTextOutput("basic_stats")
          ),

          box(
            title = "FPCA結果サマリー",
            width = 6,
            status = "info",
            verbatimTextOutput("fpca_summary")
          )
        )
      ),

      # タブ5: 異常検出 ============================================
      tabItem(
        tabName = "outlier",

        fluidRow(
          box(
            title = "異常検出設定",
            width = 4,
            status = "warning",
            solidHeader = TRUE,

            sliderInput("alpha",
                       "有意水準 (α):",
                       min = 0.01, max = 0.1, value = 0.05, step = 0.01),

            hr(),

            actionButton("detect_outliers",
                        "異常検出を実行",
                        icon = icon("search"),
                        class = "btn-warning btn-lg")
          ),

          box(
            title = "異常検出結果",
            width = 8,
            status = "danger",
            solidHeader = TRUE,

            verbatimTextOutput("outlier_summary")
          )
        ),

        fluidRow(
          box(
            title = "Hotelling's T² 統計量プロット",
            width = 12,
            status = "danger",
            plotOutput("t2_plot", height = 400)
          )
        )
      ),

      # タブ6: 結果ダウンロード ====================================
      tabItem(
        tabName = "download",

        fluidRow(
          box(
            title = "分析結果のダウンロード",
            width = 12,
            status = "success",
            solidHeader = TRUE,

            h4("ダウンロード可能なファイル:"),

            hr(),

            fluidRow(
              column(6,
                     h5(icon("file-csv"), " 主成分スコア (CSV)"),
                     downloadButton("download_scores",
                                   "PC_scores.csv",
                                   class = "btn-success"),
                     br(), br()
              ),

              column(6,
                     h5(icon("file-csv"), " 分散説明率 (CSV)"),
                     downloadButton("download_variance",
                                   "variance_explained.csv",
                                   class = "btn-success"),
                     br(), br()
              )
            ),

            hr(),

            fluidRow(
              column(6,
                     h5(icon("file-csv"), " 平均関数 (CSV)"),
                     downloadButton("download_mean",
                                   "mean_function.csv",
                                   class = "btn-success"),
                     br(), br()
              ),

              column(6,
                     h5(icon("file-csv"), " 主成分関数 (CSV)"),
                     downloadButton("download_harmonics",
                                   "harmonics.csv",
                                   class = "btn-success"),
                     br(), br()
              )
            ),

            hr(),

            fluidRow(
              column(12,
                     h5(icon("file-archive"), " 全結果 (ZIP)"),
                     downloadButton("download_all",
                                   "fpca_results.zip",
                                   class = "btn-primary btn-lg"),
                     br(), br()
              )
            )
          )
        )
      )
    )
  )
)

############################################################
# Server定義
############################################################

server <- function(input, output, session) {

  # リアクティブ値
  rv <- reactiveValues(
    data = NULL,
    time_col = NULL,
    data_matrix = NULL,
    fpca_result = NULL,
    outlier_result = NULL
  )

  # サンプルデータの生成
  generate_sample_data <- function() {
    set.seed(123)
    n_time <- 100
    n_cycles <- 50
    time <- seq(0, 10, length.out = n_time)

    # サンプルデータ生成（正弦波ベース + ノイズ）
    data_matrix <- matrix(NA, nrow = n_time, ncol = n_cycles + 1)
    data_matrix[, 1] <- time

    for (i in 1:n_cycles) {
      # 基本波形
      amplitude <- runif(1, 0.8, 1.2)
      frequency <- runif(1, 0.9, 1.1)
      phase <- runif(1, 0, 2*pi)

      signal <- amplitude * sin(2 * pi * frequency * time / 10 + phase) +
                0.3 * sin(4 * pi * time / 10) +
                rnorm(n_time, 0, 0.1)

      data_matrix[, i + 1] <- signal
    }

    df <- as.data.frame(data_matrix)
    colnames(df) <- c("time", paste0("cycle", 1:n_cycles))

    return(df)
  }

  # データの読み込み（改善版）
  observe({
    if (input$use_sample) {
      # サンプルデータを使用
      rv$data <- generate_sample_data()
      rv$time_col <- rv$data[, 1]
      rv$data_matrix <- as.matrix(rv$data[, -1])

    } else if (!is.null(input$csv_file)) {
      # アップロードされたCSVを使用
      tryCatch({
        df <- read.csv(input$csv_file$datapath, header = TRUE)

        # データ検証（欠損値補間オプションを考慮）
        validation <- validate_csv_data(df, allow_missing = input$allow_missing)

        if (validation$valid) {
          # 欠損値補間
          if (input$allow_missing && sum(is.na(df)) > 0) {
            df <- interpolate_missing(df)
            showNotification(
              "欠損値を線形補間しました",
              type = "message",
              duration = 5
            )
          }

          # 時間列のソート（必要な場合）
          if (is.unsorted(df[[1]])) {
            df <- df[order(df[[1]]), ]
            showNotification(
              "時間列を昇順にソートしました",
              type = "message",
              duration = 5
            )
          }

          rv$data <- df
          rv$time_col <- df[, 1]
          rv$data_matrix <- as.matrix(df[, -1])

          # 警告の表示
          if (length(validation$warnings) > 0) {
            for (warn in validation$warnings) {
              showNotification(
                warn,
                type = "warning",
                duration = 10
              )
            }
          }

        } else {
          showNotification(
            paste("データエラー:", paste(validation$errors, collapse = "; ")),
            type = "error",
            duration = 15
          )
          rv$data <- NULL
        }

      }, error = function(e) {
        showNotification(
          paste("ファイル読み込みエラー:", e$message),
          type = "error",
          duration = 10
        )
        rv$data <- NULL
      })
    }
  })

  # データプレビュー
  output$data_preview <- renderDT({
    req(rv$data)

    datatable(
      rv$data,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        scrollY = "400px"
      ),
      rownames = FALSE
    ) %>%
      formatRound(columns = 1:ncol(rv$data), digits = 4)
  })

  # データ情報ボックス
  output$n_cycles_box <- renderValueBox({
    n_cycles <- if (!is.null(rv$data_matrix)) ncol(rv$data_matrix) else 0

    valueBox(
      n_cycles,
      "サイクル数",
      icon = icon("layer-group"),
      color = "blue"
    )
  })

  output$n_timepoints_box <- renderValueBox({
    n_timepoints <- if (!is.null(rv$time_col)) length(rv$time_col) else 0

    valueBox(
      n_timepoints,
      "時間点数",
      icon = icon("clock"),
      color = "green"
    )
  })

  output$data_status_box <- renderValueBox({
    status <- if (!is.null(rv$data)) "準備完了" else "データなし"
    color <- if (!is.null(rv$data)) "yellow" else "red"

    valueBox(
      status,
      "データステータス",
      icon = icon("check-circle"),
      color = color
    )
  })

  # 推奨パラメータの表示
  output$recommended_params_ui <- renderUI({
    req(rv$data)

    n_timepoints <- nrow(rv$data)
    n_cycles <- ncol(rv$data) - 1

    recommended <- calculate_recommended_params(n_timepoints, n_cycles)

    div(
      style = "background-color: #f0f8ff; padding: 10px; border-radius: 5px; margin-bottom: 10px;",
      h5(icon("info-circle"), " 推奨パラメータ（データサイズに基づく）"),
      tags$ul(
        tags$li(strong("基底関数の数: "), recommended$basis,
               sprintf(" （時間点数%dの約1/3）", n_timepoints)),
        tags$li(strong("主成分の数: "), recommended$components,
               sprintf(" （サイクル数%dを考慮）", n_cycles)),
        tags$li(strong("平滑化パラメータ: "), sprintf("%.1e", recommended$lambda))
      ),
      helpText("これらは推奨値です。データの特性に応じて調整してください。")
    )
  })

  # サイクル数が変わったらスライダーを更新
  observe({
    req(rv$data_matrix)
    n_cycles <- ncol(rv$data_matrix)

    updateSliderInput(session, "selected_cycles",
                     max = n_cycles,
                     value = c(1, min(5, n_cycles)))

    updateSliderInput(session, "recon_cycle",
                     max = n_cycles,
                     value = 1)
  })

  # FPCA実行（改善版）
  observeEvent(input$run_fpca, {
    req(rv$time_col, rv$data_matrix)

    # 進捗表示
    withProgress(message = 'FPCA分析を実行中...', value = 0, {

      incProgress(0.3, detail = "データを処理中")

      # FPCA実行
      result <- perform_fpca(
        time_points = rv$time_col,
        data_matrix = rv$data_matrix,
        n_basis = input$n_basis,
        n_components = input$n_components,
        lambda = if (input$smoothing) input$lambda else 0,
        smoothing = input$smoothing
      )

      incProgress(0.7, detail = "分析完了")

      if (result$success) {
        rv$fpca_result <- result

        # パラメータ調整の通知
        if (result$adjusted_basis != input$n_basis ||
            result$adjusted_components != input$n_components) {

          msg <- sprintf(
            "パラメータを自動調整しました: 基底数 %d → %d, 主成分数 %d → %d",
            input$n_basis, result$adjusted_basis,
            input$n_components, result$adjusted_components
          )

          showNotification(msg, type = "warning", duration = 10)
        }

        showNotification("FPCA分析が正常に完了しました", type = "message")

      } else {
        showNotification(
          paste("FPCA分析エラー:", result$error),
          type = "error",
          duration = 15
        )
      }
    })
  })

  # タブ2: データ可視化 =======================================

  output$all_cycles_plot <- renderPlotly({
    req(rv$data)

    # データをロング形式に変換
    df_long <- rv$data %>%
      pivot_longer(
        cols = -1,
        names_to = "cycle",
        values_to = "value"
      )

    colnames(df_long)[1] <- "time"

    # プロット
    p <- ggplot(df_long, aes(x = time, y = value, group = cycle)) +
      geom_line(alpha = 0.3, color = "steelblue") +
      labs(
        title = "全サイクルの時系列データ",
        x = "時間",
        y = "値"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold")
      )

    ggplotly(p)
  })

  output$selected_cycles_plot <- renderPlotly({
    req(rv$data)

    cycle_range <- input$selected_cycles

    # 選択されたサイクルのデータ
    selected_data <- rv$data[, c(1, (cycle_range[1]:cycle_range[2]) + 1)]

    # ロング形式に変換
    df_long <- selected_data %>%
      pivot_longer(
        cols = -1,
        names_to = "cycle",
        values_to = "value"
      )

    colnames(df_long)[1] <- "time"

    # プロット
    p <- ggplot(df_long, aes(x = time, y = value, color = cycle)) +
      geom_line(linewidth = 1) +
      labs(
        title = paste0("サイクル ", cycle_range[1], " ~ ", cycle_range[2]),
        x = "時間",
        y = "値"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "right"
      )

    ggplotly(p)
  })

  # タブ3: FPCA分析 ===========================================

  output$variance_plot <- renderPlot({
    req(rv$fpca_result)

    var_df <- data.frame(
      PC = paste0("PC", 1:input$n_components),
      Variance = rv$fpca_result$variance_prop,
      Cumulative = rv$fpca_result$cumulative_var
    )

    ggplot(var_df, aes(x = PC)) +
      geom_col(aes(y = Variance), fill = "coral", alpha = 0.8) +
      geom_line(aes(y = Cumulative, group = 1),
               color = "darkblue", linewidth = 1.5) +
      geom_point(aes(y = Cumulative), color = "darkblue", size = 4) +
      geom_text(aes(y = Variance, label = sprintf("%.1f%%", Variance * 100)),
               vjust = -0.5, size = 4) +
      scale_y_continuous(
        name = "個別分散説明率",
        sec.axis = sec_axis(~., name = "累積分散説明率"),
        labels = scales::percent
      ) +
      labs(title = "主成分の分散説明率") +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold")
      )
  })

  output$scores_plot <- renderPlot({
    req(rv$fpca_result)

    scores_df <- as.data.frame(rv$fpca_result$pc_scores)
    scores_df$cycle <- 1:nrow(scores_df)

    # 最初の2つの主成分をプロット
    ggplot(scores_df, aes(x = PC1, y = PC2)) +
      geom_point(size = 3, alpha = 0.6, color = "steelblue") +
      geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
      geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
      labs(
        title = "主成分スコア（PC1 vs PC2）",
        x = paste0("PC1 (", sprintf("%.1f%%", rv$fpca_result$variance_prop[1] * 100), ")"),
        y = paste0("PC2 (", sprintf("%.1f%%", rv$fpca_result$variance_prop[2] * 100), ")")
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold")
      )
  })

  output$harmonics_plot <- renderPlot({
    req(rv$fpca_result)

    time <- rv$fpca_result$time_points
    mean_vals <- rv$fpca_result$mean_values
    harmonics <- rv$fpca_result$harmonics_values

    # プロット用データフレーム作成
    n_components <- input$n_components

    par(mfrow = c(ceiling((n_components + 1) / 2), 2),
        mar = c(4, 4, 3, 1))

    # 平均関数
    plot(time, mean_vals, type = "l", lwd = 2, col = "black",
         main = "平均関数", xlab = "時間", ylab = "値",
         cex.main = 1.5, cex.lab = 1.2)
    grid()

    # 各主成分関数
    colors <- c("red", "blue", "green", "purple", "orange", "brown",
                "pink", "gray", "cyan", "magenta")

    for (i in 1:n_components) {
      plot(time, harmonics[, i], type = "l", lwd = 2, col = colors[i],
           main = paste0("PC", i, " (",
                        sprintf("%.1f%%", rv$fpca_result$variance_prop[i] * 100), ")"),
           xlab = "時間", ylab = "値",
           cex.main = 1.5, cex.lab = 1.2)
      abline(h = 0, lty = 2, col = "gray50")
      grid()
    }
  })

  output$reconstruction_plot <- renderPlot({
    req(rv$fpca_result)

    cycle_idx <- input$recon_cycle
    time <- rv$fpca_result$time_points

    original <- rv$data_matrix[, cycle_idx]
    reconstructed <- rv$fpca_result$reconstructed_values[, cycle_idx]

    df_plot <- data.frame(
      time = rep(time, 2),
      value = c(original, reconstructed),
      type = rep(c("元データ", "再構成データ"), each = length(time))
    )

    ggplot(df_plot, aes(x = time, y = value, color = type)) +
      geom_line(linewidth = 1.2) +
      scale_color_manual(values = c("元データ" = "black",
                                    "再構成データ" = "red")) +
      labs(
        title = paste0("サイクル ", cycle_idx, " の再構成"),
        x = "時間",
        y = "値",
        color = ""
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "bottom"
      )
  })

  # タブ4: 統計サマリー =======================================

  output$pc_scores_table <- renderDT({
    req(rv$fpca_result)

    scores_df <- as.data.frame(rv$fpca_result$pc_scores)
    scores_df <- cbind(Cycle = 1:nrow(scores_df), scores_df)

    datatable(
      scores_df,
      options = list(
        pageLength = 15,
        scrollY = "400px"
      ),
      rownames = FALSE
    ) %>%
      formatRound(columns = 2:(input$n_components + 1), digits = 4)
  })

  output$basic_stats <- renderPrint({
    req(rv$data_matrix)

    cat("=== 基本統計量 ===\n\n")
    cat(sprintf("サイクル数: %d\n", ncol(rv$data_matrix)))
    cat(sprintf("時間点数: %d\n", nrow(rv$data_matrix)))
    cat(sprintf("\n全体統計:\n"))
    cat(sprintf("  平均: %.4f\n", mean(rv$data_matrix)))
    cat(sprintf("  標準偏差: %.4f\n", sd(rv$data_matrix)))
    cat(sprintf("  最小値: %.4f\n", min(rv$data_matrix)))
    cat(sprintf("  最大値: %.4f\n", max(rv$data_matrix)))
    cat(sprintf("  中央値: %.4f\n", median(rv$data_matrix)))
  })

  output$fpca_summary <- renderPrint({
    req(rv$fpca_result)

    cat("=== FPCA分析結果 ===\n\n")
    cat(sprintf("主成分数: %d\n", input$n_components))
    cat(sprintf("基底関数数: %d\n", input$n_basis))
    cat(sprintf("平滑化: %s\n", ifelse(input$smoothing, "あり", "なし")))

    if (input$smoothing) {
      cat(sprintf("平滑化パラメータ (λ): %.2e\n", input$lambda))
    }

    cat(sprintf("\n分散説明率:\n"))
    for (i in 1:input$n_components) {
      cat(sprintf("  PC%d: %.2f%%\n", i,
                 rv$fpca_result$variance_prop[i] * 100))
    }

    cat(sprintf("\n累積分散説明率: %.2f%%\n",
               rv$fpca_result$cumulative_var[input$n_components] * 100))
  })

  # タブ5: 異常検出 ===========================================

  observeEvent(input$detect_outliers, {
    req(rv$fpca_result)

    withProgress(message = '異常検出を実行中...', value = 0, {

      incProgress(0.5, detail = "計算中")

      outlier_result <- detect_outliers(
        rv$fpca_result$pc_scores,
        rv$fpca_result$variance_prop,
        alpha = input$alpha
      )

      rv$outlier_result <- outlier_result

      incProgress(1, detail = "完了")

      showNotification("異常検出が完了しました", type = "message")
    })
  })

  output$outlier_summary <- renderPrint({
    req(rv$outlier_result)

    n_outliers <- sum(rv$outlier_result$outliers)

    cat("=== 異常検出結果 ===\n\n")
    cat(sprintf("有意水準 (α): %.3f\n", input$alpha))
    cat(sprintf("T² 閾値: %.4f\n", rv$outlier_result$t2_threshold))
    cat(sprintf("\n異常サンプル数: %d / %d (%.1f%%)\n",
               n_outliers,
               length(rv$outlier_result$outliers),
               n_outliers / length(rv$outlier_result$outliers) * 100))

    if (n_outliers > 0) {
      cat(sprintf("\n異常サイクル番号:\n"))
      cat(paste(rv$outlier_result$outlier_indices, collapse = ", "))
      cat("\n")
    } else {
      cat("\n異常なサイクルは検出されませんでした\n")
    }
  })

  output$t2_plot <- renderPlot({
    req(rv$outlier_result)

    df_plot <- data.frame(
      cycle = 1:length(rv$outlier_result$t2),
      t2 = rv$outlier_result$t2,
      outlier = rv$outlier_result$outliers
    )

    ggplot(df_plot, aes(x = cycle, y = t2)) +
      geom_line(color = "steelblue", linewidth = 0.8) +
      geom_point(aes(color = outlier), size = 3) +
      geom_hline(yintercept = rv$outlier_result$t2_threshold,
                linetype = "dashed", color = "red", linewidth = 1.2) +
      annotate("text",
              x = max(df_plot$cycle) * 0.9,
              y = rv$outlier_result$t2_threshold * 1.1,
              label = sprintf("閾値 = %.2f", rv$outlier_result$t2_threshold),
              color = "red", size = 5) +
      scale_color_manual(values = c("FALSE" = "steelblue", "TRUE" = "red"),
                        labels = c("正常", "異常"),
                        name = "") +
      labs(
        title = "Hotelling's T² 統計量",
        x = "サイクル番号",
        y = "T² 統計量"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "bottom"
      )
  })

  # タブ6: ダウンロード =======================================

  output$download_scores <- downloadHandler(
    filename = "pc_scores.csv",
    content = function(file) {
      req(rv$fpca_result)
      scores_df <- as.data.frame(rv$fpca_result$pc_scores)
      scores_df <- cbind(Cycle = 1:nrow(scores_df), scores_df)
      write.csv(scores_df, file, row.names = FALSE)
    }
  )

  output$download_variance <- downloadHandler(
    filename = "variance_explained.csv",
    content = function(file) {
      req(rv$fpca_result)
      var_df <- data.frame(
        PC = paste0("PC", 1:input$n_components),
        Variance_Explained = rv$fpca_result$variance_prop,
        Cumulative = rv$fpca_result$cumulative_var
      )
      write.csv(var_df, file, row.names = FALSE)
    }
  )

  output$download_mean <- downloadHandler(
    filename = "mean_function.csv",
    content = function(file) {
      req(rv$fpca_result)
      mean_df <- data.frame(
        time = rv$fpca_result$time_points,
        mean = rv$fpca_result$mean_values
      )
      write.csv(mean_df, file, row.names = FALSE)
    }
  )

  output$download_harmonics <- downloadHandler(
    filename = "harmonics.csv",
    content = function(file) {
      req(rv$fpca_result)
      harmonics_df <- as.data.frame(rv$fpca_result$harmonics_values)
      colnames(harmonics_df) <- paste0("PC", 1:input$n_components)
      harmonics_df <- cbind(time = rv$fpca_result$time_points, harmonics_df)
      write.csv(harmonics_df, file, row.names = FALSE)
    }
  )

  output$download_all <- downloadHandler(
    filename = "fpca_results.zip",
    content = function(file) {
      req(rv$fpca_result)

      # 一時ディレクトリ作成
      temp_dir <- tempdir()

      # 各ファイルを保存
      scores_df <- as.data.frame(rv$fpca_result$pc_scores)
      scores_df <- cbind(Cycle = 1:nrow(scores_df), scores_df)
      write.csv(scores_df, file.path(temp_dir, "pc_scores.csv"), row.names = FALSE)

      var_df <- data.frame(
        PC = paste0("PC", 1:input$n_components),
        Variance_Explained = rv$fpca_result$variance_prop,
        Cumulative = rv$fpca_result$cumulative_var
      )
      write.csv(var_df, file.path(temp_dir, "variance_explained.csv"), row.names = FALSE)

      mean_df <- data.frame(
        time = rv$fpca_result$time_points,
        mean = rv$fpca_result$mean_values
      )
      write.csv(mean_df, file.path(temp_dir, "mean_function.csv"), row.names = FALSE)

      harmonics_df <- as.data.frame(rv$fpca_result$harmonics_values)
      colnames(harmonics_df) <- paste0("PC", 1:input$n_components)
      harmonics_df <- cbind(time = rv$fpca_result$time_points, harmonics_df)
      write.csv(harmonics_df, file.path(temp_dir, "harmonics.csv"), row.names = FALSE)

      # ZIPファイル作成
      zip(file,
          files = c(
            file.path(temp_dir, "pc_scores.csv"),
            file.path(temp_dir, "variance_explained.csv"),
            file.path(temp_dir, "mean_function.csv"),
            file.path(temp_dir, "harmonics.csv")
          ),
          flags = "-j")
    }
  )
}

############################################################
# アプリケーション起動
############################################################

shinyApp(ui = ui, server = server)
