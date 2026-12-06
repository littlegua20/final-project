install.packages("ggplot2")
install.packages("dplyr")
library(ggplot2)
library(dplyr)

# 1. 讀取現有摘要資料
df <- read.csv("blackjack_30_runs_summary.csv")
df$Rounds_factor <- factor(
  df$Rounds,
  levels = c(100, 1000, 10000),
  labels = c("100", "1,000", "10,000")
)

# 2. 預先計算各回合數的跨次平均值，方便精準標上數字標籤
summary_df <- df %>%
  group_by(Rounds_factor) %>%
  summarise(
    mean_val = mean(MeanAbsoluteDifferencePerRound, na.rm = TRUE),
    .groups = "drop"
  )

# 3. 繪製散點圖 + 平均趨勢線
p_example3 <- ggplot(df, aes(x = Rounds_factor, y = MeanAbsoluteDifferencePerRound)) +
  # 灰點：每一次模擬的結果 (n = 30)
  geom_jitter(aes(color = "各次模擬結果"), width = 0.12, size = 2.8, alpha = 0.75) +
  # 藍線：跨次平均值的變化趨勢
  stat_summary(
    fun = mean, geom = "line", aes(group = 1, color = "跨次模擬平均值"),
    linewidth = 1.4
  ) +
  # 藍點：各樣本數下的 30 次模擬平均值
  stat_summary(
    fun = mean, geom = "point", aes(color = "跨次模擬平均值"),
    size = 5
  ) +
  # 藍點旁的數值標籤 (0.772, 0.185, 0.058)
  geom_text(
    data = summary_df,
    aes(x = Rounds_factor, y = mean_val, label = sprintf("%.3f", mean_val)),
    color = "#1f77b4", fontface = "bold", size = 5.5,
    hjust = -0.35, vjust = -0.4
  ) +
  scale_color_manual(
    name = NULL,
    values = c("各次模擬結果" = "#A9A9A9", "跨次模擬平均值" = "#1f77b4")
  ) +
  scale_y_continuous(limits = c(0, 2.35), breaks = seq(0, 2.0, by = 0.5)) +
  labs(
    title = "Absolute Mean Difference by Sample Size",
    x = "模擬局數 n",
    y = "每局平均差異絕對值",
    caption = "資料來源：blackjack_30_runs_summary.csv（n = 30 次重複模擬，單局下注 10 單位）"
  ) +
  theme_minimal(base_size = 18) +
  theme(
    plot.title = element_text(face = "bold", size = 20, margin = margin(b = 14)),
    axis.title = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    legend.text = element_text(size = 14),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray85")
  )

print(p_example3)