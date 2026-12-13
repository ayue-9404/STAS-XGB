# ============================================================
# STAS XGBoost
# OOB Calibration Curve
# ============================================================

library(ggplot2)

# ============================================================
# 1. 检查 df_dca
# ============================================================

if (!exists("df_dca")) {
  stop("没有找到 df_dca，请先运行前面的 OOB 预测代码。")
}

if (!all(c("STAS", "pred") %in% names(df_dca))) {
  stop("df_dca 中必须包含 STAS 和 pred 两列。")
}


# ============================================================
# 2. 删除缺失值
# ============================================================

cal_data <- df_dca[
  complete.cases(
    df_dca$STAS,
    df_dca$pred
  ),
]


# ============================================================
# 3. 检查数据
# ============================================================

cat("============================================\n")
cat("Calibration data\n")
cat("============================================\n")

cat("N =", nrow(cal_data), "\n")

cat(
  "STAS positive =",
  sum(cal_data$STAS == 1),
  "\n"
)

cat(
  "STAS negative =",
  sum(cal_data$STAS == 0),
  "\n"
)

cat(
  "Prediction range =",
  round(min(cal_data$pred), 4),
  "-",
  round(max(cal_data$pred), 4),
  "\n\n"
)


# ============================================================
# 4. 按预测概率分成10组
# ============================================================

# 使用 rank 避免大量相同预测概率导致 cut() 出错

cal_data$group <- cut(
  rank(cal_data$pred, ties.method = "first"),
  breaks = quantile(
    rank(cal_data$pred, ties.method = "first"),
    probs = seq(0, 1, 0.1)
  ),
  include.lowest = TRUE,
  labels = FALSE
)


# ============================================================
# 5. 计算每组平均预测概率和实际发生率
# ============================================================

calibration <- aggregate(
  cbind(pred, STAS) ~ group,
  data = cal_data,
  FUN = mean
)


# 重命名

names(calibration) <- c(
  "Group",
  "Predicted",
  "Observed"
)


# ============================================================
# 6. 计算每组样本量
# ============================================================

group_size <- table(
  cal_data$group
)

calibration$N <- as.numeric(
  group_size[
    as.character(calibration$Group)
  ]
)


# ============================================================
# 7. 查看校准数据
# ============================================================

cat("============================================\n")
cat("Calibration table\n")
cat("============================================\n")

print(calibration)

cat("\n")


# ============================================================
# 8. Calibration intercept
# ============================================================

eps <- 1e-6

pred_clip <- pmin(
  pmax(
    cal_data$pred,
    eps
  ),
  1 - eps
)

logit_pred <- qlogis(
  pred_clip
)


cal_intercept_model <- glm(
  STAS ~ offset(logit_pred),
  data = cal_data,
  family = binomial()
)

cal_intercept <- coef(
  cal_intercept_model
)[1]


# ============================================================
# 9. Calibration slope
# ============================================================

cal_slope_model <- glm(
  STAS ~ logit_pred,
  data = cal_data,
  family = binomial()
)

cal_slope <- coef(
  cal_slope_model
)[2]


# ============================================================
# 10. Brier score
# ============================================================

brier <- mean(
  (
    cal_data$STAS -
      cal_data$pred
  )^2
)


# ============================================================
# 11. 输出校准指标
# ============================================================

cat("============================================\n")
cat("Calibration statistics\n")
cat("============================================\n")

cat(
  "Calibration intercept =",
  round(cal_intercept, 3),
  "\n"
)

cat(
  "Calibration slope =",
  round(cal_slope, 3),
  "\n"
)

cat(
  "Brier score =",
  round(brier, 3),
  "\n\n"
)


# ============================================================
# 12. Ideal calibration line
# ============================================================

ideal <- data.frame(
  Predicted = c(0, 1),
  Observed = c(0, 1)
)


# ============================================================
# 13. 绘制校准曲线
# ============================================================

p_cal <- ggplot() +
  
  # Ideal line
  geom_line(
    data = ideal,
    aes(
      x = Predicted,
      y = Observed
    ),
    color = "black",
    linewidth = 1
  ) +
  
  # Calibration curve
  geom_line(
    data = calibration,
    aes(
      x = Predicted,
      y = Observed
    ),
    color = "#D7191C",
    linewidth = 1.3
  ) +
  
  # Calibration points
  geom_point(
    data = calibration,
    aes(
      x = Predicted,
      y = Observed
    ),
    color = "#D7191C",
    size = 3
  ) +
  
  # 45-degree reference line
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "gray40",
    linewidth = 0.8
  ) +
  
  # X axis
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.1),
    expand = c(0, 0)
  ) +
  
  # Y axis
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.1),
    expand = c(0, 0)
  ) +
  
  # Labels
  labs(
    title = "Calibration Curve",
    subtitle = "STAS XGBoost Model",
    x = "Predicted Probability",
    y = "Observed Probability"
  ) +
  
  # SCI style
  theme_classic(
    base_size = 14
  ) +
  
  theme(
    
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.8
    ),
    
    axis.line = element_blank(),
    
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 16
    ),
    
    plot.subtitle = element_text(
      hjust = 0.5,
      size = 13
    ),
    
    axis.title = element_text(
      size = 14
    ),
    
    axis.text = element_text(
      size = 12
    )
  )


# ============================================================
# 14. 显示
# ============================================================

print(p_cal)


# ============================================================
# 15. 保存 TIFF
# ============================================================

ggsave(
  filename = "STAS_XGBoost_OOB_Calibration.tiff",
  plot = p_cal,
  width = 7,
  height = 6,
  units = "in",
  dpi = 600,
  compression = "lzw"
)


# ============================================================
# 16. 保存 PDF
# ============================================================

ggsave(
  filename = "STAS_XGBoost_OOB_Calibration.pdf",
  plot = p_cal,
  width = 7,
  height = 6,
  units = "in"
)


# ============================================================
# 17. 保存校准数据
# ============================================================

write.csv(
  calibration,
  "STAS_XGBoost_OOB_Calibration_Data.csv",
  row.names = FALSE
)


# ============================================================
# 18. 保存校准指标
# ============================================================

calibration_statistics <- data.frame(
  Calibration_Intercept = cal_intercept,
  Calibration_Slope = cal_slope,
  Brier_Score = brier
)

write.csv(
  calibration_statistics,
  "STAS_XGBoost_OOB_Calibration_Statistics.csv",
  row.names = FALSE
)


# ============================================================
# 19. 完成
# ============================================================

cat("\n")
cat("============================================\n")
cat("Calibration completed!\n")
cat("============================================\n")

cat(
  "Calibration curve: ",
  "STAS_XGBoost_OOB_Calibration.tiff\n"
)

cat(
  "Calibration data: ",
  "STAS_XGBoost_OOB_Calibration_Data.csv\n"
)

cat(
  "Calibration statistics: ",
  "STAS_XGBoost_OOB_Calibration_Statistics.csv\n"
)