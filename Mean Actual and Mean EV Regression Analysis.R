install.packages("ggplot2")
install.packages("dplyr")
library(ggplot2)

library(dplyr)

df <- read.csv("blackjack_30_runs_summary.csv")
df$Rounds_factor <- factor(
  df$Rounds,
  levels = c(100, 1000, 10000),
  labels = c("100", "1,000", "10,000")
)

# 1. 計算各組迴歸係數、相關係數 r、R^2 與 p-value
reg_stats <- df %>%
  group_by(Rounds_factor) %>%
  summarise(
    n = n(),
    intercept = coef(lm(MeanActualPerRound ~ MeanEVPerRound))[1],
    slope = coef(lm(MeanActualPerRound ~ MeanEVPerRound))[2],
    r = cor(MeanEVPerRound, MeanActualPerRound),
    r_sq = summary(lm(MeanActualPerRound ~ MeanEVPerRound))$r.squared,
    p_val = summary(lm(MeanActualPerRound ~ MeanEVPerRound))$coefficients[2, 4],
    label_text = sprintf("y = %.3f + %.3fx\nr = %.3f (p = %.4f)", intercept, slope, r, p_val),
    .groups = "drop"
  )

print(reg_stats)

# 2. 繪製含 45度理想線(橘虛線)、OLS迴歸線(實線) 與方程式標註的散佈圖
okabe_ito <- c("#0072B2", "#E69F00", "#009E73")

p2_reg <- ggplot(df, aes(x = MeanEVPerRound, y = MeanActualPerRound, color = Rounds_factor)) +
  # 理論理想線 y = x
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "#D55E00", linewidth = 1) +
  # 實際資料配適的 OLS 線性迴歸線
  geom_smooth(method = "lm", se = TRUE, alpha = 0.15, linewidth = 1.1) +
  geom_point(size = 3, alpha = 0.85) +
  # 加上迴歸方程式與 r 值文字標註
  geom_text(
    data = reg_stats,
    aes(x = -Inf, y = Inf, label = label_text),
    hjust = -0.08, vjust = 1.25,
    size = 4.5, fontface = "bold", color = "gray20",
    inherit.aes = FALSE
  ) +
  facet_wrap(
    ~ Rounds_factor,
    scales = "free",
    labeller = labeller(Rounds_factor = function(x) paste0("Rounds = ", x))
  ) +
  scale_color_manual(values = okabe_ito) +
  labs(
    title = "         平均每局實際損益與理論期望值之迴歸分析",
    subtitle = "實線為 OLS 迴歸配適線（含 95% 信賴區間），橘色虛線為 y = x 理論基準線",
    x = " Mean EV Per Round (單位)",
    y = "Mean Actual Per Round (單位)",
      ) +
  theme_bw(base_size = 18) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 20),
    plot.subtitle = element_text(size = 14, color = "gray30"),
    strip.background = element_rect(fill = "#F0F0F0"),
    strip.text = element_text(face = "bold", size = 16)
  )

print(p2_reg)