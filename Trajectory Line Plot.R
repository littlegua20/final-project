# 計算整體平均理論期望值與各階段實際均值
overall_mean_ev <- mean(df$MeanEVPerRound)
stage_summary <- df %>%
  group_by(Rounds_factor) %>%
  summarise(mean_actual = mean(MeanActualPerRound), .groups = "drop")

p3 <- ggplot(df, aes(x = Rounds_factor, y = MeanActualPerRound, group = Run)) +
  geom_line(color = "#0072B2", alpha = 0.4, linewidth = 0.9) +
  geom_point(color = "#0072B2", alpha = 0.5, size = 2) +
  geom_hline(yintercept = overall_mean_ev, linetype = "dashed", color = "#D55E00", linewidth = 1.3) +
  geom_line(
    data = stage_summary,
    aes(x = Rounds_factor, y = mean_actual, group = 1),
    color = "#009E73", linewidth = 1.8
  ) +
  geom_point(
    data = stage_summary,
    aes(x = Rounds_factor, y = mean_actual, group = 1),
    color = "#009E73", size = 4, shape = 18
  ) +
  annotate(
    "text", x = 2.8, y = overall_mean_ev + 0.25,
    label = sprintf("整體平均 EV = %.3f", overall_mean_ev),
    color = "#D55E00", fontface = "bold", size = 5.5
  ) +
  labs(
    title = "圖 3：30 次獨立模擬之平均單局損益收斂軌跡（大數法則驗證）",
    subtitle = "藍線為個別模擬路徑（n = 30），綠線為 30 次模擬平均實際損益",
    x = "模擬回合數 (Rounds)",
    y = "平均每局實際損益 (單位)",
    caption = "資料來源：blackjack_30_runs_summary.csv"
  ) +
  theme_minimal(base_size = 18) +
  theme(
    plot.title = element_text(face = "bold", size = 20),
    plot.subtitle = element_text(size = 14, color = "gray30"),
    panel.grid.minor = element_blank()
  )

print(p3)