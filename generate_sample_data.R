# サンプルデータ生成スクリプト
set.seed(123)

n_time <- 100
n_cycles <- 50
time <- seq(0, 10, length.out = n_time)

# データマトリクスの初期化
data_matrix <- matrix(NA, nrow = n_time, ncol = n_cycles + 1)
data_matrix[, 1] <- time

# 各サイクルのデータ生成
for (i in 1:n_cycles) {
  # パラメータのランダム化
  amplitude <- runif(1, 0.8, 1.2)
  frequency <- runif(1, 0.9, 1.1)
  phase <- runif(1, 0, 2*pi)
  
  # 信号生成（正弦波 + 高周波成分 + ノイズ）
  signal <- amplitude * sin(2 * pi * frequency * time / 10 + phase) +
            0.3 * sin(4 * pi * time / 10) +
            rnorm(n_time, 0, 0.1)
  
  data_matrix[, i + 1] <- signal
}

# データフレームに変換
df <- as.data.frame(data_matrix)
colnames(df) <- c("time", paste0("cycle", 1:n_cycles))

# CSV出力
write.csv(df, "sample_data.csv", row.names = FALSE)

cat("サンプルデータを生成しました: sample_data.csv\n")
cat(sprintf("時間点数: %d\n", n_time))
cat(sprintf("サイクル数: %d\n", n_cycles))
