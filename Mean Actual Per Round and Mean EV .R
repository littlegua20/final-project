install.packages("ggplot2")
library(ggplot2)

df <- read.csv("blackjack_30_runs_summary.csv")
df$Rounds_factor <- factor(
  df$Rounds,
  levels = c(100, 1000, 10000),
  labels = c("100", "1,000", "10,000")
)

# 色盲友善 Okabe-Ito 配色
okabe_ito <- c("#0072B2", "#E69F00", "#009E73")

p2_mean <- ggplot(df, aes(x = MeanEVPerRound, y = MeanActualPerRound, color = Rounds_factor)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "#D55E00", linewidth = 1.1) +
  geom_point(size = 3.2, alpha = 0.85) +
  facet_wrap(
    ~ Rounds_factor,
    scales = "free",
    labeller = labeller(Rounds_factor = function(x) paste0("Rounds = ", x))
  ) +
  scale_color_manual(values = okabe_ito) +
  labs(
    title = " Mean EV Per Round vs. Mean Actual Per Round ",
    subtitle = "橘色虛線代表 y = x（平均實際損益等於平均理論期望值），n = 30 次模擬，單局下注 10 單位",
    x = " Mean EV Per Round (單位)",
    y = " Mean Actual Per Round (單位)",
   
  ) +
  theme_bw(base_size = 18) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 20),
    plot.subtitle = element_text(size = 14, color = "gray30"),
    strip.background = element_rect(fill = "#F0F0F0"),
    strip.text = element_text(face = "bold", size = 16)
  )

print(p2_mean)