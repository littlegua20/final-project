圖表一：各回合數下的平均誤差收斂盒鬚圖（Boxplot + Jitter）
install.packages("ggplot2")
library(ggplot2)
install.packages("dplyr")
library(dplyr)

df <- read.csv("blackjack_30_runs_summary.csv")
df$Rounds_factor <- factor(df$Rounds, levels = c(100, 1000, 10000), labels = c("100", "1,000", "10,000"))

# 色盲友善 Okabe-Ito 配色
okabe_ito <- c("#0072B2", "#E69F00", "#009E73")

p1 <- ggplot(df, aes(x = Rounds_factor, y = MeanDifferencePerRound, fill = Rounds_factor)) +
  geom_boxplot(width = 0.45, alpha = 0.8, outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 1.5, alpha = 0.75, color = "#333333") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#D55E00", linewidth = 1.2) +
  scale_fill_manual(values = okabe_ito) +
  labs(
    title = "                       不同模擬回合數之單局平均誤差收斂情形",
    subtitle ="                        實際損益與理論期望值差額（Actual - EV，n = 30 次模擬，單局下注 10 單位）",
    x = "模擬回合數 (Rounds)",
    y = "Mean Difference (單位)",
   
  ) +
  theme_minimal(base_size = 18) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 10, color = "gray30"),
    panel.grid.minor = element_blank()
  )

print(p1)