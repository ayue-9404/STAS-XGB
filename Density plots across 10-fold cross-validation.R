# ============================================================
# STAS XGBoost
# 10-fold Cross-validation OOF Prediction Density Plot
# ============================================================

library(ggplot2)

# ============================================================
# 1. 检查 OOF 预测
# ============================================================

if (!exists("oof_pred")) {
  stop("没有找到 oof_pred，请先运行10折交叉验证代码。")
}

if (!exists("y")) {
  stop("没有找到 y，请先运行数据准备代码。")
}


# ============================================================
# 2. 构建密度图数据
# ============================================================

density_data <- data.frame(
  
  STAS = factor(
    y,
    levels = c(0, 1),
    labels = c(
      "STAS negative",
      "STAS positive"
    )
  ),
  
  Probability = oof_pred
)


# 删除缺失
density_data <- density_data[
  complete.cases(
    density_data
  ),
]


# ============================================================
# 3. 查看数据
# ============================================================

cat("============================================\n")
cat("OOF prediction density data\n")
cat("============================================\n")

cat(
  "N =",
  nrow(density_data),
  "\n\n"
)

print(
  summary(
    density_data$Probability
  )
)


# ============================================================
# 4. 绘制密度图
# ============================================================

p_density <- ggplot(
  
  density_data,
  
  aes(
    x = Probability,
    fill = STAS,
    color = STAS
  )
) +
  
  # 密度曲线
  geom_density(
    alpha = 0.30,
    linewidth = 1.2,
    adjust = 1
  ) +
  
  # X轴
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(
      0,
      1,
      0.1
    ),
    expand = c(0, 0)
  ) +
  
  # Y轴
  scale_y_continuous(
    expand = expansion(
      mult = c(0, 0.05)
    )
  ) +
  
  # 颜色
  scale_fill_manual(
    values = c(
      "STAS negative" = "#377EB8",
      "STAS positive" = "#E41A1C"
    )
  ) +
  
  scale_color_manual(
    values = c(
      "STAS negative" = "#377EB8",
      "STAS positive" = "#E41A1C"
    )
  ) +
  
  # 标签
  labs(
    title = "Distribution of Predicted Probabilities",
    subtitle = "STAS XGBoost 10-fold Cross-validation",
    x = "Predicted Probability",
    y = "Density",
    fill = NULL,
    color = NULL
  ) +
  
  # SCI风格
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
    ),
    
    legend.position = c(
      0.75,
      0.80
    ),
    
    legend.background = element_blank()
  )


# ============================================================
# 5. 显示
# ============================================================

print(
  p_density
)


# ============================================================
# 6. 保存 TIFF
# ============================================================

ggsave(
  
  filename = "STAS_XGBoost_10Fold_OOF_Prediction_Density.tiff",
  
  plot = p_density,
  
  width = 7,
  
  height = 6,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
)


# ============================================================
# 7. 保存 PDF
# ============================================================

ggsave(
  
  filename = "STAS_XGBoost_10Fold_OOF_Prediction_Density.pdf",
  
  plot = p_density,
  
  width = 7,
  
  height = 6,
  
  units = "in"
)


# ============================================================
# 8. 保存数据
# ============================================================

write.csv(
  
  density_data,
  
  "STAS_XGBoost_10Fold_OOF_Density_Data.csv",
  
  row.names = FALSE
)


# ============================================================
# 9. 完成
# ============================================================

cat("\n")
cat("============================================\n")
cat("Density plot completed!\n")
cat("============================================\n")

cat(
  "TIFF: STAS_XGBoost_10Fold_OOF_Prediction_Density.tiff\n"
)

cat(
  "PDF: STAS_XGBoost_10Fold_OOF_Prediction_Density.pdf\n"
)