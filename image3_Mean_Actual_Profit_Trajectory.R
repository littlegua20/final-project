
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

# 3. 計算整體平均初始期望損益
overall_mean_ev <- mean(
  df$MeanEVPerRound[df$Rounds == 10000]
)

# 4. 計算不同模擬局數下的跨次平均實際損益
stage_summary <- df %>%
  group_by(Rounds_factor) %>%
  summarise(
    mean_actual = mean(MeanActualPerRound),
    .groups = "drop"
  )

# 5. 繪製模擬路徑圖
p3 <- ggplot(
  df,
  aes(
    x = Rounds_factor,
    y = MeanActualPerRound,
    group = Run
  )
) +
  geom_line(
    aes(color = "各次模擬路徑"),
    alpha = 0.35,
    linewidth = 0.7
  ) +
  geom_point(
    aes(color = "各次模擬路徑"),
    alpha = 0.5,
    size = 2
  ) +
  geom_hline(
    data = data.frame(EV = overall_mean_ev),
    aes(
      yintercept = EV,
      color = "整體平均初始期望損益"
    ),
    linetype = "dashed",
    linewidth = 0.9
  ) +
  geom_line(
    data = stage_summary,
    aes(
      x = Rounds_factor,
      y = mean_actual,
      group = 1,
      color = "跨次平均實際損益"
    ),
    inherit.aes = FALSE,
    linewidth = 1.3
  ) +
  geom_point(
    data = stage_summary,
    aes(
      x = Rounds_factor,
      y = mean_actual,
      color = "跨次平均實際損益"
    ),
    inherit.aes = FALSE,
    size = 4
  ) +
  annotate(
    "text",
    x = 2.7,
    y = overall_mean_ev,
    label = sprintf(
      "整體平均 EV = %.3f",
      overall_mean_ev
    ),
    color = "#D55E00",
    vjust = -1.5,
    fontface = "bold",
    size = 4.5
  ) +
  scale_color_manual(
    values = c(
      "各次模擬路徑" = "#0072B2",
      "跨次平均實際損益" = "#009E73",
      "整體平均初始期望損益" = "#D55E00"
    )
  ) +
  labs(
    title = "30 次重複模擬之平均實際損益變化",
    subtitle = "共 30 次重複模擬，每局下注 10 點",
    x = "累積模擬局數",
    y = "每局平均實際損益（點／局）",
    color = NULL,
    caption = "資料來源：blackjack_30_runs_summary.csv"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# 6. 顯示圖表
print(p3)

# 7. 儲存圖表
ggsave(
  "Mean_Actual_Profit_Trajectory.png",
  plot = p3,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)
