
# 1. 安裝及載入套件
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
library(ggplot2)

# 2. 讀取詳細牌局資料
df <- read.csv("blackjack_run01_10000_results.csv")

# 3. 計算每局平均初始期望損益及平均實際損益
df$MeanEV <- df$CumulativeEV / df$Round
df$MeanActual <- df$CumulativeActual / df$Round

# 4. 計算每局平均差異絕對值
df$AbsoluteMeanDifference <- abs(df$MeanActual - df$MeanEV)

# 5. 繪製收斂折線圖
p2 <- ggplot(
  df,
  aes(x = Round, y = AbsoluteMeanDifference)
) +
  geom_line(
    color = "#0072B2",
    linewidth = 0.9
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#D55E00",
    linewidth = 0.8
  ) +
  scale_x_continuous(
    breaks = seq(0, 10000, by = 1000)
  ) +
  labs(
    title = "每局平均差異絕對值之收斂情形",
    subtitle = "第 1 次模擬實驗（共 10,000 局，每局下注 10 點）",
    x = "累積模擬局數",
    y = "每局平均差異絕對值（點／局）",
    caption = "資料來源：blackjack_run01_10000_results.csv"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# 6. 顯示圖表
print(p2)

# 7. 儲存圖表
ggsave(
  "Absolute_Mean_Difference_Convergence.png",
  plot = p2,
  width = 12,
  height = 7,
  dpi = 300
)
