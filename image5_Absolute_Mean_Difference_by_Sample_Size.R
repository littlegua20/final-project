
# 1. 安裝及載入套件
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}

library(ggplot2)
library(dplyr)

# 2. 讀取模擬統計彙整資料
df <- read.csv("blackjack_30_runs_summary.csv")

df$Rounds_factor <- factor(
  df$Rounds,
  levels = c(100, 1000, 10000),
  labels = c("100", "1,000", "10,000")
)

# 3. 計算不同模擬局數下的跨次平均值
summary_df <- df %>%
  group_by(Rounds_factor) %>%
  summarise(
    mean_val = mean(MeanAbsoluteDifferencePerRound),
    .groups = "drop"
  )

# 4. 繪製散點及平均趨勢線
p5 <- ggplot(
  df,
  aes(
    x = Rounds_factor,
    y = MeanAbsoluteDifferencePerRound
  )
) +
  geom_jitter(
    aes(color = "各次模擬結果"),
    position = position_jitter(
      width = 0.12,
      height = 0,
      seed = 123
    ),
    size = 2.8,
    alpha = 0.65
  ) +
  stat_summary(
    fun = mean,
    geom = "line",
    aes(
      group = 1,
      color = "跨次模擬平均值"
    ),
    linewidth = 1.1
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    aes(color = "跨次模擬平均值"),
    size = 4.5
  ) +
  geom_text(
    data = summary_df,
    aes(
      x = Rounds_factor,
      y = mean_val,
      label = sprintf("%.3f", mean_val)
    ),
    inherit.aes = FALSE,
    color = "#0072B2",
    fontface = "bold",
    size = 5,
    hjust = -0.25,
    vjust = -0.6
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#D55E00",
    linewidth = 0.8
  ) +
  scale_color_manual(
    values = c(
      "各次模擬結果" = "#A9A9A9",
      "跨次模擬平均值" = "#0072B2"
    )
  ) +
  scale_y_continuous(
    breaks = seq(0, 2.5, by = 0.5)
  ) +
  labs(
    title = "不同模擬局數下之每局平均差異絕對值比較",
    subtitle = "共 30 次重複模擬，每局下注 10 點",
    x = "累積模擬局數",
    y = "每局平均差異絕對值（點／局）",
    color = NULL,
    caption = "資料來源：blackjack_30_runs_summary.csv"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# 5. 顯示圖表
print(p5)

# 6. 儲存圖表
ggsave(
  "Absolute_Mean_Difference_by_Sample_Size.png",
  plot = p5,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)
