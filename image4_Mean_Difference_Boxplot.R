
# 1. 安裝及載入套件
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)

# 2. 讀取模擬統計彙整資料
df <- read.csv("blackjack_30_runs_summary.csv")

df$Rounds_factor <- factor(
  df$Rounds,
  levels = c(100, 1000, 10000),
  labels = c("100", "1,000", "10,000")
)

# 3. 繪製箱型圖及散點圖
p4 <- ggplot(
  df,
  aes(
    x = Rounds_factor,
    y = MeanDifferencePerRound
  )
) +
  geom_boxplot(
    width = 0.45,
    fill = "#0072B2",
    color = "#333333",
    alpha = 0.55,
    outlier.shape = NA
  ) +
  geom_jitter(
    position = position_jitter(
      width = 0.12,
      height = 0,
      seed = 123
    ),
    size = 2,
    alpha = 0.65,
    color = "#333333"
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#D55E00",
    linewidth = 0.9
  ) +
  labs(
    title = "不同模擬局數下之每局平均差異分布",
    subtitle = "平均實際損益減去平均初始期望損益（共 30 次重複模擬，每局下注 10 點）",
    x = "累積模擬局數",
    y = "每局平均差異（點／局）",
    caption = "資料來源：blackjack_30_runs_summary.csv"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# 4. 顯示圖表
print(p4)

# 5. 儲存圖表
ggsave(
  "Mean_Difference_Boxplot.png",
  plot = p4,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)
