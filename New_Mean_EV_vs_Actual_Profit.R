
# 1. 安裝及載入套件
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

if (!requireNamespace("patchwork", quietly = TRUE)) {
  install.packages("patchwork")
}

library(ggplot2)
library(patchwork)

# 2. 讀取詳細牌局資料
df <- read.csv("blackjack_run01_10000_results.csv")

# 3. 計算每局平均初始期望損益及平均實際損益
df$MeanEV <- df$CumulativeEV / df$Round
df$MeanActual <- df$CumulativeActual / df$Round

# 4. 建立雙折線圖
p1 <- ggplot(df, aes(x = Round)) +
  geom_line(
    aes(y = MeanEV, color = "平均初始期望損益"),
    linewidth = 0.9
  ) +
  geom_line(
    aes(y = MeanActual, color = "平均實際損益"),
    linewidth = 0.9
  ) +
  scale_color_manual(
    values = c(
      "平均初始期望損益" = "#0072B2",
      "平均實際損益" = "#D55E00"
    )
  ) +
  scale_x_continuous(
    breaks = seq(0, 10000, by = 1000)
  ) +
  labs(
    x = "累積模擬局數",
    y = "每局平均損益（點／局）",
    color = NULL
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# 5. 完整原始圖，並以虛線框標示放大區域
p1_full <- p1 +
  annotate(
    "rect",
    xmin = 1000, xmax = 10000,
    ymin = 0, ymax = 0.6,
    fill = NA,
    color = "gray40",
    linetype = "dashed"
  ) +
  labs(
    title = "(a) 完整模擬過程（1～10,000 局）"
  )

# 6. 局部放大圖
p1_zoom <- p1 +
  coord_cartesian(
    xlim = c(1000, 10000),
    ylim = c(0, 0.6),
    expand = FALSE
  ) +
  labs(
    title = "(b) 局部放大（1,000～10,000 局）"
  )

# 7. 合併兩張圖
p1_combined <- (p1_full / p1_zoom) +
  plot_layout(
    heights = c(1, 1),
    guides = "collect"
  ) +
  plot_annotation(
    title = "平均初始期望損益與平均實際損益之比較",
    subtitle = "第 1 次模擬實驗（共 10,000 局，每局下注 10 點）",
    caption = "資料來源：blackjack_run01_10000_results.csv",
    theme = theme(
      plot.title = element_text(
        size = 20,
        face = "bold"
      )
    )
  ) &
  theme(legend.position = "bottom")

# 8. 顯示合併後的圖表
print(p1_combined)

# 9. 儲存合併後的圖表
ggsave(
  "Mean_EV_vs_Actual_Profit.png",
  plot = p1_combined,
  width = 12,
  height = 10,
  dpi = 300
)
